(ns geschichte.server.queries
  "What `geschichte.server` answers about a repository besides Git's protocol:
  refs, commits, files, and what changed or uses what in the code. Everything is
  read from the Git objects and the index of `geschichte.code`; nothing has to be
  checked out."
  (:require [clojure.string :as str]
            [geschichte.code :as code]
            [geschichte.code.available :as available]
            [geschichte.code.checks :as checks]
            [geschichte.code.project :as project]
            [geschichte.diff :as diff]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.object :as object]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.util Date HashSet PriorityQueue]
           [java.util.concurrent ArrayBlockingQueue ExecutionException ExecutorService Executors Future
            FutureTask RejectedExecutionException ThreadFactory ThreadPoolExecutor TimeUnit TimeoutException]))

(defn- refuse! [status message]
  (throw (ex-info message {:type ::refused :status status})))

;; ---------------------------------------------------------------------------
;; Revisions, commits and files

(defn- full-name
  "The name of the served ref that `name` means: all of it, or that of a tag or
  branch. The current branch for nil."
  [{:keys [conn] :as object-store} name]
  (let [candidates (if (contains? #{nil "" "HEAD"} name)
                     [(repo/current-ref conn)]
                     [name (str "refs/" name) (str "refs/tags/" name) (str "refs/heads/" name)])
        served (ls-refs/served-refs object-store (set candidates))]
    (first (filter served candidates))))

(defn- oid-of
  "The object that `rev`, an OID or the name of a ref, stands for."
  [object-store rev]
  (or (when (re-matches #"[0-9a-f]{40}" (or rev ""))
        (when (store/object object-store rev) rev))
      (when-let [name (full-name object-store rev)]
        (:oid (get (ls-refs/served-refs object-store #{name}) name)))
      (refuse! 404 (str "Unknown revision: " (or rev "HEAD")))))

(defn- commit-of [object-store rev]
  (or (first (reachable/commit-oids object-store [(oid-of object-store rev)]))
      (refuse! 404 (str "Not a commit: " rev))))

(defn- person [line]
  (if-let [[_ name email seconds] (re-matches #"(?s)(.*?) ?<(.*)> (-?\d+) [+-]\d+" (or line ""))]
    {:name name :email email :time (Date. (* 1000 (long (parse-long seconds))))}
    {:name (or line "")}))

(defn- describe [object-store oid]
  (let [{:keys [tree parents author committer message]} (object/parse-commit (store/read-payload object-store oid))]
    {:commit oid :tree tree :parents (vec parents) :author (person author) :committer (person committer)
     :message message}))

(defn- commits
  "The latest `limit` commits up to `rev`, the newest first, a commit before its
  parents where their times allow."
  [object-store rev limit]
  (let [queue (PriorityQueue. 16 ^java.util.Comparator
                              (fn [left right] (compare [(:time right) (:oid right)] [(:time left) (:oid left)])))
        seen (HashSet.)
        visit! #(when (.add seen %) (.add queue (reachable/commit object-store %)))]
    (visit! (commit-of object-store rev))
    (loop [found []]
      (let [{:keys [oid parents]} (when (< (count found) limit) (.poll queue))]
        (if oid
          (do (run! visit! parents)
              (recur (conj found (describe object-store oid))))
          found)))))

(defn- kind [mode]
  (case mode ("40000" "040000") "directory" "160000" "submodule" "120000" "link" "file"))

(defn- entry-at
  "The `:kind` and `:oid` of what is at `path` in a commit."
  [object-store rev path]
  (reduce (fn [{:keys [kind oid]} name]
            (or (when (= "directory" kind)
                  (some #(when (= name (:name %)) {:kind (geschichte.server.queries/kind (:mode %)) :oid (:oid %)})
                        (object/parse-tree (store/read-payload object-store oid))))
                (refuse! 404 (str "No such file: " path))))
          {:kind "directory" :oid (:tree (reachable/commit object-store (commit-of object-store rev)))}
          (remove str/blank? (str/split (or path "") #"/"))))

(defn- listing [object-store rev path]
  (let [{:keys [oid] found :kind} (entry-at object-store rev path)]
    (when-not (= "directory" found) (refuse! 404 (str "Not a directory: " path)))
    (mapv (fn [{:keys [name mode oid]}] {:name name :kind (kind mode) :mode mode :oid oid})
          (object/parse-tree (store/read-payload object-store oid)))))

(def ^:private max-file-bytes
  "Larger files are not sent, as they would have to fit in memory."
  (* 64 1024 1024))

(defn- content [object-store rev path]
  (let [{:keys [oid kind]} (entry-at object-store rev path)]
    (when-not (#{"file" "link"} kind) (refuse! 404 (str "Not a file: " path)))
    (let [found (store/read-payload-within object-store oid max-file-bytes)]
      (when (= :too-large found)
        (refuse! 422 (str "This file is too large for the server to send. Clone the repository instead: " path)))
      found)))

;; ---------------------------------------------------------------------------
;; Differences

(def ^:private max-text-bytes
  "Larger files are only said to differ."
  (* 1024 1024))

(defn- text
  "The text of a file, or nil for other contents."
  [payload]
  (when (and (not= :too-large payload)
             (<= (alength ^bytes payload) (long max-text-bytes))
             (not-any? zero? (take 8000 payload)))
    (String. ^bytes payload "UTF-8")))

(defn- file-difference [object-store readers patch? [path [old new]]]
  (let [largest (max (long max-text-bytes) (long (or (when (some-> readers seq) (code/max-bytes path {:readers readers})) 0)))
        [before after] (map #(when % (store/read-payload-within object-store % largest)) [old new])
        code (when (some-> readers seq)
               (try (code/diff path before after {:readers readers})
                    (catch Exception error {:errors {:diff (ex-message error)}})))
        texts (map #(if % (text %) "") [before after])]
    (cond-> {:path path :status (cond (nil? old) "added" (nil? new) "deleted" :else "modified")
             :before old :after new}
      code (assoc :code code)
      (and patch? (every? some? texts))
      (assoc :patch (diff/unified (diff/diff-text (first texts) (second texts))
                                  {:heading (diff/heading-pattern path)
                                   :a-name (if old (str "a/" path) "/dev/null")
                                   :b-name (if new (str "b/" path) "/dev/null")})))))

(defn- difference
  "What changed from one commit to another, by default from its first parent."
  [object-store readers {:strs [from to patch path]} max-files]
  (let [to (commit-of object-store to)
        from (if from
               (commit-of object-store from)
               (first (:parents (reachable/commit object-store to))))
        tree #(when % (:tree (reachable/commit object-store %)))
        changed (sort-by key (code/changed-files object-store
                                                 #(or (nil? path) (= path %) (str/starts-with? % (str path "/")))
                                                 (tree from) (tree to)))]
    (cond-> {:from from :to to
             :files (mapv (partial file-difference object-store readers (not= "false" patch))
                          (take max-files changed))}
      (< max-files (count changed)) (assoc :more (- (count changed) max-files)))))

;; ---------------------------------------------------------------------------
;; The index

(defn readers
  "The readers of all formats whose libraries are there, set up for a branch."
  [conn ref object-store]
  (available/readers conn {:ref ref :object-store object-store}))

(defn- daemons ^ThreadFactory [name]
  (reify ThreadFactory
    (newThread [_ task] (doto (Thread. task ^String name) (.setDaemon true)))))

(defn indexer
  "What keeps the indexes of many repositories up to date in the background, two
  refs at a time. Close it with `close!`."
  []
  {:running (atom {}) ; [conn ref] -> FutureTask, and what is worked out
   :answers (atom []) ; the last of these, `[key answer]`
   :stopped? (atom false)
   ;; These take long, so there is one at a time, beside the index.
   :questions (ThreadPoolExecutor. 1 1 0 TimeUnit/SECONDS (ArrayBlockingQueue. 16) (daemons "geschichte-questions"))
   :current (atom {}) ; [conn ref] -> the commit that is indexed
   :programs (project/shared)
   :threads (Executors/newFixedThreadPool 2 (daemons "geschichte-index"))})

(defn close!
  "Stop indexing and wait for what is being written. An index that is not done
  continues where it stopped, next time. Repositories can be closed after this."
  [{:keys [stopped? ^ExecutorService threads ^ExecutorService questions]}]
  (reset! stopped? true)
  (.shutdownNow questions)
  (.shutdownNow threads)
  ;; It reads the repositories as well, but has nothing to finish.
  (.awaitTermination questions 60 TimeUnit/SECONDS)
  (when-not (.awaitTermination threads 60 TimeUnit/SECONDS)
    (throw (ex-info "The index is still being written" {:type ::still-indexing}))))

(defn index!
  "Bring the index of a branch or tag up to date. Returns a Future."
  ^Future [{:keys [running current ^ExecutorService threads]} {:keys [conn] :as object-store} readers ref]
  (let [key [conn ref]
        task (FutureTask.
              (fn []
                (try
                  (let [{:keys [commit]} (code/index! conn {:ref ref :readers (readers conn ref object-store)
                                                            :object-store object-store})]
                    (swap! current assoc key commit))
                  (finally (swap! running dissoc key)))))
        started (get (swap! running #(if (% key) % (assoc % key task))) key)]
    (when (identical? task started) (.execute threads task))
    started))

(defn- indexed!
  "Wait until a ref is indexed, but not longer than a client would."
  [{:keys [current patience-ms] :as indexer} {:keys [conn] :as object-store} readers name]
  (when-not readers (refuse! 404 "The code in this repository is not indexed"))
  (let [ref (or (full-name object-store name) (refuse! 404 (str "Unknown ref: " (or name "HEAD"))))
        tip #(commit-of object-store ref)]
    (loop [attempt 1]
      (when-not (= (tip) (get @current [conn ref]))
        (try (.get (index! indexer object-store readers ref) (or patience-ms 20000) TimeUnit/MILLISECONDS)
             (catch TimeoutException _
               (refuse! 503 "The index is being built. Try again in a while."))
             (catch ExecutionException error (throw (ex-cause error))))
        ;; What was running may have begun before the last push.
        (when (< attempt 3) (recur (inc attempt)))))
    ref))

;; ---------------------------------------------------------------------------

(defn- affected
  "What the changes since `from`, or in the last commit, may affect at a ref."
  [{:keys [conn] :as object-store} indexer readers {:strs [from to tests]} opts]
  (let [ref (indexed! indexer object-store readers to)
        ;; One state of the index and its commit, also when someone pushes meanwhile.
        db @conn
        index (reify clojure.lang.IDeref (deref [_] db))
        tip (code/indexed-commit db ref)
        base (if from
               (let [from (commit-of object-store from)]
                 (or (reachable/merge-base object-store from tip)
                     (refuse! 400 (str "Nothing in common with " from))))
               (first (:parents (reachable/commit object-store tip))))
        changes (code/changed conn base tip {:object-store object-store :readers (readers conn ref object-store)})
        rows (code/affected index changes (assoc opts :ref ref :object-store object-store))]
    {:from base :to tip :unknown (:unknown (meta rows))
     :rows (if (= "true" tests) (filterv (comp code/test-file? :path) rows) rows)}))

(def ^:private longest-ms
  "How long a server works on one question about what code does."
  (* 5 60 1000))

(defn- limits
  "For a question from somebody else, about code that can be made to take any time."
  [stopped?]
  (let [end (+ (System/currentTimeMillis) (long longest-ms))]
    {:cancel (reify clojure.lang.IDeref (deref [_] (or @stopped? (< end (System/currentTimeMillis)))))
     :most 60000000 :most-facts 5000000 :most-bytes 16000000}))

(defn- outcome
  "What `f` returns as `{:answer}`, or as `{:refused [status message]}` why there is none."
  [stopped? f]
  (try {:answer (binding [checks/*limits* (limits stopped?)] (f))}
       (catch Exception e
         (let [{:keys [kind] :datahike/keys [canceled]} (ex-data e)]
           (cond
             (= :settings kind) {:refused [400 (ex-message e)]}
             (= :unknown-name kind) {:refused [404 (ex-message e)]}
             (or canceled (= :too-much kind))
             {:refused [422 (str "This program is too much for the server" (when-not canceled (str ": " (ex-message e))) ". Try `ges code` on your machine.")]}
             :else (throw e))))))

(defn- worked-out!
  "What `f` returns, once for all that ask with the same `key`: that has the commits it
  is about, so the answer stays the same. A client does not wait for longer than in
  `indexed!`, and gets it when it asks again."
  [{:keys [running answers stopped? patience-ms ^ExecutorService questions]} readers key f]
  (when-not readers (refuse! 404 "The code in this repository is not indexed"))
  (let [known (fn [] (some (fn [[k found]] (when (= key k) found)) @answers))
        task (FutureTask. (fn [] (try (or (known) ; just now
                                          (let [found (outcome stopped? f)]
                                            (when-not @stopped? (swap! answers #(vec (take 50 (cons [key found] %)))))
                                            found))
                                      (finally (swap! running dissoc key)))))
        wait! (fn [^Future started]
                (when (identical? task started)
                  (try (.execute questions task)
                       (catch RejectedExecutionException _
                         (swap! running dissoc key)
                         (refuse! 503 (if @stopped? "The server is about to stop." "There are too many questions already. Try again in a while.")))))
                (try (.get started (or patience-ms 20000) TimeUnit/MILLISECONDS)
                     (catch TimeoutException _ (refuse! 503 "The code is being read. Try again in a while."))
                     (catch ExecutionException error (throw (ex-cause error)))))
        {:keys [answer refused]} (or (known) (wait! (get (swap! running #(if (% key) % (assoc % key task))) key)))]
    (if refused (refuse! (first refused) (second refused)) answer)))

(defn- how-read
  "What to know about these answers."
  [found]
  (when-let [{:keys [light? unread]} (meta found)] {:light light? :unread (vec (take 100 unread))}))

(defn- check
  "What the checks find in a commit, with `from` only what is new since they parted."
  [object-store {:keys [programs] :as indexer} readers {:strs [from to tests]}]
  (let [to (commit-of object-store to)
        from (when from
               (let [from (commit-of object-store from)]
                 (or (reachable/merge-base object-store from to) (refuse! 400 (str "Nothing in common with " from)))))
        tests? (= "true" tests)]
    (worked-out! indexer readers [::check from to tests?]
                 (fn []
                   (let [{:keys [project settings]} (project/of-commit object-store programs to {:tests? tests?})
                         found (project/check-versions project settings (or from :none) to {:tests? tests?})]
                     (merge (how-read found)
                            {:from from :to to :findings found
                             :checks (update-vals (select-keys (:checks settings) (map :check found)) :about)}))))))

(defn- ask [object-store {:keys [programs] :as indexer} readers question name rev]
  (when-not (checks/questions (keyword question))
    (refuse! 400 (str "The parameter 'question' is one of " (str/join ", " (sort (map clojure.core/name (keys checks/questions)))))))
  (let [commit (commit-of object-store rev)]
    (worked-out! indexer readers [::ask commit question name]
                 (fn []
                   (let [{:keys [project settings]} (project/of-commit object-store programs commit nil)
                         rows (project/ask-version project settings commit (keyword question) [name])]
                     (merge (how-read rows) {:rows rows}))))))

(defn- number [text default maximum]
  (min maximum (or (some-> text parse-long (max 0)) default)))

(defn answer
  "The answer to the question `what` with its `parameters`, strings by name:

    refs                          the served branches and tags, and `:head`
    commits     rev n             the latest commits up to a revision
    tree        rev path          what is in a directory
    file        rev path          the bytes of a file
    diff        from to path patch  what changed between two commits, or from the
                                  first parent of `to`. For each file, its `:patch`
                                  and what it means for the `:code`
    definitions name ref          where a name is defined
    uses        name ref text     what refers to it
    impact      name ref text     and what a change of it may affect through that
    affected    from to tests text  what the changes on `to`, a branch or tag, since
                                  it left `from` may affect, or those since the first
                                  parent of `to`. Only tests for \"true\"
    history     name ref          the commits that changed its definition
    check       from to tests     what the checks of `geschichte.code.checks` find in the
                                  Clojure code at `to`, as `:findings`, or only what
                                  is new since it left `from`. `:light` and `:unread` tell
                                  what can be missing, see `geschichte.code.project/check`
    ask         question name rev the answers to one of its questions, as
                                  \"affected\", or \"key-reads\" with a key as `name`, in
                                  `:rows`, also with `:light` and `:unread`

  Forms have their first line as `:summary`, or all of the `:text` when that is
  \"true\", and in `definitions`. `impact` and `affected` return them as `:rows`, and
  as `:unknown` the names by which something may be missing, see `geschichte.code`.

  A revision is an OID, or the name of a branch or tag; the current branch if none
  is given. `readers` is a function of the connection, a ref and the object store
  that returns the readers for `geschichte.code`, or nil for no such questions."
  [{:keys [conn] :as object-store} indexer readers what {:strs [rev n path ref name text] :as parameters}]
  (let [readers-of (fn [ref] (when readers (readers conn ref object-store)))
        asked (fn [] (if (str/blank? name)
                       (refuse! 400 "The parameter 'name' is missing")
                       (if (str/starts-with? name ":") (keyword (subs name 1)) name)))
        opts {:object-store object-store :brief? (not= "true" text)}]
    (case what
      "refs" {:head (repo/current-ref conn)
              :refs (into {} (map (fn [[name {:keys [oid]}]] [name oid]))
                          (ls-refs/served-refs object-store (constantly true)))}
      "commits" (commits object-store rev (number n 30 1000))
      "tree" (listing object-store rev path)
      "file" (content object-store rev path)
      "diff" (difference object-store
                         (readers-of (or (full-name object-store (get parameters "to")) (repo/current-ref conn)))
                         parameters 300)
      "definitions" (let [name (asked) ref (indexed! indexer object-store readers ref)]
                      (code/definitions conn name {:ref ref :object-store object-store}))
      "uses" (let [name (asked) ref (indexed! indexer object-store readers ref)]
               (code/uses conn name (assoc opts :ref ref)))
      "impact" (let [name (asked) ref (indexed! indexer object-store readers ref)
                     rows (code/impact conn name (assoc opts :ref ref))]
                 {:rows rows :unknown (:unknown (meta rows))})
      "affected" (affected object-store indexer readers parameters opts)
      "history" (let [name (asked) ref (indexed! indexer object-store readers ref)]
                  (vec (code/history @conn name {:ref ref :readers (readers-of ref)})))
      "check" (check object-store indexer readers parameters)
      "ask" (do (asked) (ask object-store indexer readers (get parameters "question") name rev))
      (refuse! 404 (str "Unknown question: " what)))))
