(ns geschichte.code.python
  "What the rules of lesart find in Python: where text from outside gets
  (`lesart.taint`), and which code calls which (`lesart.flow`). Experimental."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [datahike.db :as db]
            [lesart.flow :as flow]
            [lesart.project :as project]
            [lesart.python.flow :as python]
            [lesart.taint :as taint]))

(set! *warn-on-reflection* true)

(def checks
  "What each check is about, by its name."
  (merge
   (into {} (for [[misuse about] {"sql" "gets into an SQL statement. Give it as a parameter."
                                  "command" "decides which program runs, or gets into the command of a shell."
                                  "code" "is evaluated as code."
                                  "path" "names a file. With `../` it can name any file."
                                  "html" "gets into a page without being escaped."
                                  "redirect" "decides where a visitor is sent."
                                  "request" "decides which address the program itself calls."
                                  "ldap" "gets into a search of a directory."
                                  "xpath" "gets into an XPath expression."
                                  "objects" "becomes objects of any class."
                                  "session" "gets into the session, which other code may trust."}]
              [(keyword (str misuse "-from-outside")) {:about (str "Text from a request " about)}]))
   {:weak-hash {:about "A hash that can be forged, like MD5, unless it is not for security."}
    :weak-random {:about "Random numbers that can be guessed. Use `secrets`."}
    :insecure-cookie {:about "A cookie that is also sent without encryption."}
    :debugger {:about "The debugger of a web server runs code for all who reach it."}
    :no-check-of-the-certificate {:about "A connection whose other end can be anybody."}}))

(defn python-file? [path] (str/ends-with? (str path) ".py"))

(defn settings-file? "Those that tell where packages begin." [path]
  (boolean (re-find #"(^|/)(pyproject\.toml|setup\.py)$" (str path))))

(defn program
  "`files`, `[path text]` for each, as a database for `findings` and `answers`.
  `paths` are those of settings files."
  [paths files]
  (let [opts (:python (project/settings paths (constantly "")))]
    {:files (into {} (map (fn [[path text]] [(python/module-name opts path) {:path path :text text}])) files)
     :db (d/db-with (db/empty-db flow/schema {:schema-flexibility :read :keep-history? false})
                    (flow/transaction (taint/facts opts files)))}))

(defn- module-of
  "The file that has the code `name`: its module has the longest name that fits."
  [files name]
  (loop [name name]
    (when name
      (or (files name)
          (recur (second (re-matches #"(.*)\.[^.]*" name)))))))

(defn- place [files code offset]
  (let [{:keys [path ^String text]} (module-of files code)]
    (cond-> {:code code :path path}
      (and text offset (<= 0 (long offset) (count text)))
      (assoc :line (inc (count (filter #(= \newline %) (subs text 0 offset))))))))

(def ^:private in-order (partial sort-by (juxt (comp str :path) #(or (:line %) 0) (comp str :check) (comp str :code))))

(defn findings
  "Maps with the `:check`, and the `:path`, `:line` and `:code` of the place."
  [{:keys [files db]}]
  (let [ask (fn [rule] (d/q [:find '?function '?misuse '?offset :in '$ '%
                             :where (list rule '?f '?site '?m) '[?f :name ?function] '[?m :name ?misuse] '[(get-else $ ?site :offset -1) ?offset]]
                            db taint/rules))
        named {"url" "redirect" "deserialize" "objects"}]
    (vec (in-order
          (distinct
           (concat (for [[code misuse offset] (ask 'finding) :let [misuse (subs misuse 1)]
                         ;; This one is safe if the start is checked, which most do.
                         :when (not= "resolved path" misuse)]
                     (assoc (place files code offset) :check (keyword (str (get named misuse misuse) "-from-outside"))))
                   (for [[code kind offset] (d/q '[:find ?function ?kind ?offset :in $ %
                                                   :where (warning ?f ?site ?kind) [?f :name ?function] [(get-else $ ?site :offset -1) ?offset]]
                                                 db taint/rules)]
                     (assoc (place files code offset) :check (keyword (str/replace kind " " "-"))))))))))

(def questions
  {:callers {:about "Who calls a function." :in [:name]
             :query '[:find [?other ...] :in $ % ?name :where [?f :name ?name] (edge ?o ?f) [?o :name ?other]]}
   :callees {:about "What a function calls." :in [:name]
             :query '[:find [?other ...] :in $ % ?name :where [?f :name ?name] (edge ?f ?o) [?o :name ?other]]}
   :affected {:about "What can behave differently if a function changes: all that calls it, directly or through others." :in [:name]
              :query '[:find [?other ...] :in $ % ?name :where [?f :name ?name] (reaches ?o ?f) [?o :name ?other]]}})

(defn answers [{:keys [files db]} question name]
  (let [{:keys [query]} (or (questions question)
                            (throw (ex-info (str "unknown question '" (clojure.core/name question) "' about Python, there are "
                                                 (str/join ", " (map clojure.core/name (sort (keys questions)))))
                                            {:exit 129 :kind :usage})))]
    (when (empty? (d/q '[:find ?f :in $ ?name :where [?f :name ?name] (or [_ :label ?f] [?f :module true])] db name))
      (throw (ex-info (str "nothing is called '" name "'") {:exit 1 :kind :unknown-name :name name})))
    (vec (in-order (map #(place files % nil)
                        (d/q query db (into flow/rules '[[(reaches ?a ?b) (edge ?a ?b)] [(reaches ?a ?c) (reaches ?b ?c) (edge ?a ?b)]]) name))))))
