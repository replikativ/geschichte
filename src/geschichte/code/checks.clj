(ns geschichte.code.checks
  "Follows values through the Clojure code of a project, for the checks and the
  questions of `lesart.clojure.checks`. See `check` and `ask` in
  `geschichte.code.project`.

  The queries of a project's own checks come with its code, which somebody else may
  have written. So they can only call the functions of
  `datahike.query.resolve/safe-fns`, which have no effects."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [datahike.datom :as datom]
            [datahike.db :as db]
            [datahike.query.resolve :as resolve]
            [datahike.query.resource :as resource]
            [lesart.clojure.checks :as checks]
            [lesart.clojure.rules :as rules]))

(set! *warn-on-reflection* true)

(def settings-file
  "Where a project says what is special about its checks: see
  `lesart.clojure.checks/project`."
  "lesart.edn")

(resolve/register-fn! `checks/nearly? checks/nearly?)

(def ^:dynamic *limits*
  "What a server allows for a question from somebody else: `:cancel`, something to
  `deref` that ends the queries when it is true, `:most`, how much the rules may
  find, `:most-facts` in the code, and `:most-bytes` of it."
  nil)

(defn too-much! [message & [cause]]
  (throw (ex-info message {:exit 128 :kind :too-much} cause)))

(defn- run [query arguments]
  (binding [resolve/*symbol-resolver* resolve/safe-symbol-resolver]
    (d/q (cond-> {:query query :args (vec arguments)}
           (:cancel *limits*) (assoc :cancel (:cancel *limits*))))))

(defn q
  "`datahike.api/q` for queries that come with a project."
  [query & arguments]
  (if-let [most (:most *limits*)]
    (try (binding [resource/*max-intermediate-slots* most] (run query arguments))
         (catch Exception e
           (if (resource/limit-exceeded? e) (too-much! "there is too much to work out for this question" e) (throw e))))
    (run query arguments)))

(defn- bounded
  "As `q`, or nil if there is more to work out than `limit`."
  [limit & arguments]
  (try (binding [resource/*max-intermediate-slots* (min limit (:most *limits* limit))] (run (first arguments) (rest arguments)))
       (catch Exception e (when-not (resource/limit-exceeded? e) (throw e)))))

(def ^:private config {:schema-flexibility :read :keep-history? false})

(def ^:private api
  {:q q
   :bounded bounded
   :db-with d/db-with
   :empty (db/empty-db rules/schema config)
   :load (fn [triples]
           (db/init-db (map (fn [[e a v]] (datom/datom e a v)) triples) rules/schema config))})

(defn settings
  "What `lesart.edn` says, from its text or nil, as `lesart.clojure.checks/project`
  returns it. `others` are names of checks of other languages."
  [text others]
  (try (checks/project text others)
       (catch Exception e
         (throw (ex-info (str settings-file ": " (ex-message e)) (merge (ex-data e) {:exit 128 :kind :settings}) e)))))

(defn program
  "The database for `files`, `[path text]` for each. `unread` are others that count but
  are not in there, with why: `{:path :message}`."
  [{:keys [options]} files unread]
  (try (cond-> (checks/database api (cond-> options (:most-facts *limits*) (assoc :most (:most-facts *limits*))) files)
         (seq unread) (d/db-with (for [{:keys [path message]} unread] {:unread/path path :unread/line 1 :unread/message message})))
       (catch clojure.lang.ExceptionInfo e
         (if (= :lesart.clojure/too-much (:type (ex-data e)))
           (too-much! "values can get from anywhere to anywhere in this program, which is too much to follow" e)
           (throw e)))))

(defn light?
  "Whether a program was too much for the exact rules, see `lesart.clojure.rules/light`."
  [program]
  (checks/light? q program))

(defn unread
  "What could not be read, see `lesart.clojure.checks/unread`."
  [program]
  (checks/unread q program))

(defn facts
  "What there is to ask for in one file."
  [settings path text]
  (checks/facts q (program settings [[path text]] nil)))

(defn require-examples!
  "Refuses checks of a project that do not do what their examples say."
  [{:keys [own options]}]
  (when-let [{:keys [check wanted example found]}
             (first (try (checks/failures api own options)
                         (catch Exception e
                           (throw (ex-info (str settings-file ": " (ex-message e)) {:exit 128 :kind :settings} e)))))]
    (throw (ex-info (str settings-file ": the check " check
                         (if (= :a-report wanted) " finds nothing in its example of what it :reports: " " reports its example of what it :passes: ")
                         example)
                    {:exit 128 :kind :settings :check check :wanted wanted :found found}))))

(defn findings
  "What the checks find in a `program`."
  [{:keys [checks parameters]} program]
  (checks/run q program checks parameters))

(defn added
  "The findings that were not there `before`."
  [before after]
  (checks/added before after))

(def questions checks/questions)

(defn- unknown-name! [program asked]
  (let [end (str "/" (last (str/split asked #"/")))
        near (take 5 (sort (q '[:find [?n ...] :in $ ?end :where [?e :line _] [?e :name ?n] [(clojure.string/ends-with? ?n ?end)]] program end)))]
    (throw (ex-info (str "nothing is called '" asked "'" (when (seq near) (str ", but " (str/join ", " near)))) {:exit 1 :kind :unknown-name :name asked}))))

(defn require-question!
  "Refuses a question by a name that is not there, or with other inputs than it takes."
  [question inputs]
  (when (keyword? question)
    (let [{:keys [in]} (or (questions question)
                           (throw (ex-info (str "unknown question '" (name question) "', there are "
                                                (str/join ", " (map name (sort (keys questions)))))
                                           {:exit 129 :kind :usage})))]
      (when (not= (count in) (count (if (or (nil? inputs) (sequential? inputs)) inputs [inputs])))
        (throw (ex-info (str "the question '" (name question) "' takes " (str/join ", " (map name in))) {:exit 129 :kind :usage}))))))

(defn answers
  "To one of `lesart.clojure.checks/questions` by its name, or to a query of one's
  own with `:in $ %` and names for the `inputs`."
  [program question inputs]
  (require-question! question inputs)
  (if (keyword? question)
    (let [{:keys [in] :as known} (questions question)
          parameters (zipmap in (map str inputs))]
      (when (and (:name parameters) (empty? (q '[:find ?e :in $ ?n :where [?e :name ?n]] program (:name parameters))))
        (unknown-name! program (:name parameters)))
      (vec (checks/ask q program known parameters)))
    (let [names (mapv (fn [i] (keyword (str "input-" i))) (range (count inputs)))]
      (vec (checks/ask q program {:query question :in names} (zipmap names inputs))))))
