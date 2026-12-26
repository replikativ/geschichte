(ns geschichte.code.project
  "Questions about the code in a directory as it is now, with what was edited and
  not committed, in a Git or a Geschichte repository:

    (with-open [project (project/open \"path/to/project\")]
      (project/uses project \"app.core/start\")
      (project/affected project \"main\"))

  Each question first reads the files that changed since the last one, so an open
  project can be asked after every edit. Beside Git the index is a small database
  of its own in the Git directory, which can be deleted at any time; Git's objects
  are read where they are. A Geschichte repository has it in its database.

  History is only read for questions about it, which takes a while for the first."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.available :as available]
            [geschichte.content :as content]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.local :as local]
            [geschichte.git.local-objects :as local-objects]
            [geschichte.git.project :as project]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.revision :as revision]
            [geschichte.git.store :as store]
            [geschichte.git.work-tree :as work-tree]
            [geschichte.projection :as projection]
            [geschichte.query :as query]
            [geschichte.repo :as repo])
  (:import [java.io Closeable File]
           [java.nio.channels FileChannel FileLock]
           [java.nio.file Files NoSuchFileException OpenOption Path StandardOpenOption]))

(set! *warn-on-reflection* true)

(def worktree
  "The name under which `geschichte.code` has the files as they are now."
  "worktree")

(defrecord Project [conn object-store files read commit-oid lock release]
  Closeable
  (close [_] (release)))

(defmethod print-method Project [{:keys [root]} ^java.io.Writer writer]
  (.write writer (str "#<Project " root ">")))

(defn- reading
  "A function that reads the files in a directory, nil for one that is gone."
  [^File root]
  (fn [^String path]
    (try (Files/readAllBytes (.resolve (.toPath root) path))
         (catch NoSuchFileException _ nil)
         ;; A directory in the place of a file, say.
         (catch java.io.IOException _ nil))))

(defn- open-channel ^FileChannel [^File file]
  (FileChannel/open (.toPath file) (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/READ StandardOpenOption/WRITE])))

(defn- locking-file
  "A function that calls another one while no other process does so with `file`."
  [^File file]
  (let [monitor (.intern (str "geschichte.code.project " file))]
    (fn [f]
      (locking monitor
        (with-open [channel (open-channel file)]
          (let [lock (.lock channel)]
            (try (f) (finally (.release lock)))))))))

;; ---------------------------------------------------------------------------
;; Beside Git

(def ^:private version
  "Of what is stored beside Git: another one is made anew."
  1)

(defn- delete-tree! [^File file]
  (when (.exists file)
    (with-open [paths (Files/walk (.toPath file) (make-array java.nio.file.FileVisitOption 0))]
      (doseq [^Path path (reverse (sort (iterator-seq (.iterator paths))))] (Files/deleteIfExists path)))))

(defn- database-beside!
  "Connects to the database in `directory`, which it makes if there is none, or if
  `anew?`. Where a shallow clone ends is recorded, so that it is made anew after
  `git fetch --unshallow`."
  [^File directory {:keys [common-dir]} anew?]
  (let [marker (io/file directory "index.edn")
        shallow (io/file common-dir "shallow")
        about {:version version :shallow (when (.isFile shallow) (str/split-lines (slurp shallow)))}
        found (when (.isFile marker) (try (edn/read-string (slurp marker)) (catch Exception _ nil)))
        config (fn [id]
                 (-> (projection/default-config)
                     (assoc :store {:backend :file :path (.getPath (io/file directory "store")) :id id}
                            ;; It can be made again from what is in Git.
                            :keep-history? false :commit-graph? false)))]
    (if (and (not anew?) (= about (dissoc found :id)))
      (d/connect (config (:id found)))
      (let [id (random-uuid)]
        (delete-tree! (io/file directory "store"))
        (d/create-database (config id))
        (let [conn (d/connect (config id))]
          (repo/init! conn)
          (code/install! conn)
          ;; Last, so that what was interrupted is made again.
          (spit marker (str (pr-str (assoc about :id id)) "\n"))
          conn)))))

(defn- collect!
  "Frees what earlier versions of the index took, once that may be more than half of
  it. The caller sees to it that nobody else has the database open."
  [conn ^File directory]
  (let [size #(count (.list (io/file directory "store")))
        file (io/file directory "collected")
        before (or (when (.isFile file) (parse-long (str/trim (slurp file)))) 0)]
    (when (< (+ 2000 (* 2 (long before))) (long (size)))
      @(d/gc-storage conn (java.util.Date.) {:min-age-ms 0})
      (spit file (str (size) "\n")))))

(def ^:private open-here
  "What `in-use!` holds for this process, `{path [times channel lock]}`: a lock on a
  file is one of the whole process."
  (atom {}))

(defn- in-use!
  "Tells other processes that the database in `directory` is open. Returns a function
  that calls another one if it no longer is, for anybody."
  [^File directory]
  (let [path (.getPath directory)]
    (locking open-here
      (when-not (@open-here path)
        (let [channel (open-channel (io/file directory "open"))]
          (swap! open-here assoc path [0 channel (.lock channel 0 Long/MAX_VALUE true)])))
      (swap! open-here update-in [path 0] inc))
    (fn [f]
      (locking open-here
        (let [[times ^FileChannel channel ^FileLock lock] (@open-here path)]
          (if (< 1 (long times))
            (swap! open-here update-in [path 0] dec)
            (try
              (swap! open-here dissoc path)
              (some-> lock .release)
              (when-let [alone (.tryLock channel)]
                (try (f) (finally (.release alone))))
              (finally (.close channel)))))))))

(defn- when-alone
  "Calls `f` and returns true if only one project here has the database in `directory`
  open, and no other process."
  [^File directory f]
  (let [path (.getPath directory)]
    (locking open-here
      (let [[times ^FileChannel channel ^FileLock lock] (@open-here path)]
        (when (= 1 times)
          (some-> lock .release)
          (try
            (when-let [alone (.tryLock channel)]
              (try (f) true (finally (.release alone))))
            (finally (swap! open-here assoc-in [path 2] (.lock channel 0 Long/MAX_VALUE true)))))))))

(defn- newer?
  "Whether a database can't be opened since a later version of Datahike wrote it."
  [exception]
  (= :db-was-written-with-newer-datahike-version (:type (ex-data exception))))

(defn- open-beside!
  "`database-beside!`, which is made anew if a later version of Datahike wrote it."
  [directory repository lock]
  (or (lock #(try (database-beside! directory repository false)
                  (catch clojure.lang.ExceptionInfo e (when-not (newer? e) (throw e)))))
      (let [conn (promise)]
        (when-alone directory (fn [] (lock #(deliver conn (database-beside! directory repository true)))))
        (if (realized? conn)
          @conn
          (throw (ex-info "the index of the code is in use by a later version: close that, or update this one"
                          {:exit 128 :kind :newer-index :directory (str directory)}))))))

(defn- git-project [{:keys [^File work-tree git-dir] :as repository}]
  (when-not work-tree
    (throw (ex-info "a bare Git repository has no files that are edited" {:exit 128 :kind :bare :git-dir (str git-dir)})))
  (let [directory (doto (io/file git-dir "geschichte") .mkdirs)
        lock (locking-file (io/file directory "lock"))
        closed! (in-use! directory)
        conn (try (open-beside! directory repository lock)
                  (catch Throwable e (closed! (fn [])) (throw e)))
        object-store (local-objects/open conn repository)]
    (map->Project
     {:root work-tree :conn conn :object-store object-store :lock lock
      :object-format (local/object-format (local/read-config repository))
      :files #(work-tree/files work-tree {:tracked (work-tree/tracked repository) :exclusions (work-tree/exclusions repository)})
      :read (reading work-tree)
      :commit-oid #(local-objects/commit-oid object-store repository %)
      ;; The branch of the index is the commit that is checked out.
      :index-history! (fn []
                        (let [oid (local-objects/commit-oid object-store repository "HEAD")]
                          (when oid
                            (let [id (checkout/record-history! conn oid {:object-store object-store :history-materialization-limit Long/MAX_VALUE})
                                  ref (query/current-ref @conn)]
                              (when-not (= id (get (repo/refs conn) ref))
                                (d/transact conn [{:geschichte.ref/name ref :geschichte.ref/target {:geschichte.commit/id id}}]))))))
      :release (fn []
                 (store/close! object-store)
                 (closed! (fn [] (lock #(collect! conn directory))))
                 (d/release conn))})))

;; ---------------------------------------------------------------------------
;; Geschichte

(defn- logical-commit-oid
  "The Git OID of a revision in a Geschichte repository, whose own commits get one
  when they are asked for."
  [conn object-store expression]
  (when-let [{:geschichte.commit/keys [id]} (revision/resolve conn expression)]
    (:oid (project/persist-missing! conn object-store id))))

(defn- of-connection [conn more]
  (let [object-store (store/open conn)]
    (map->Project
     (merge {:conn conn :object-store object-store :lock (fn [f] (f)) :index-history! (fn [])
             :commit-oid #(logical-commit-oid conn object-store %)
             :release (fn [] (store/close! object-store))}
            more))))

(defn of
  "The project of a connection to a Geschichte repository: the files in its
  worktree, as `geschichte.repo/write!` leaves them. The caller releases `conn`."
  [conn]
  (of-connection conn {:root "a worktree"
                       :files #(update-vals (query/worktree @conn) (comp str :content))
                       :read #(when-let [{:keys [content]} (repo/worktree-entry @conn %)]
                                (content/read-by-id conn content))}))

(defn of-commits
  "As `of`, but of what the current branch has committed, for a repository without a
  worktree, such as one that others push to."
  [conn]
  (of-connection conn {:root "a branch" :committed? true}))

(defn of-directory
  "As `of`, but of the files in the directory `root` that is a checkout of `conn`."
  [conn root]
  (let [root (projection/canonical-file root)]
    (of-connection conn {:root root :lock (locking-file (io/file root projection/metadata-directory "code.lock"))
                         :files #(work-tree/files root {:tracked (keys (query/stage @conn))})
                         :read (reading root)})))

;; ---------------------------------------------------------------------------

(defn- git-above
  "The Git repository that a directory is in."
  [directory]
  (loop [^File directory (projection/canonical-file directory)]
    (when directory
      (or (when (.isDirectory directory) (local/discover directory))
          (recur (.getParentFile directory))))))

(defn locate
  "Which repository `directory` is in: `[:git repository]` or `[:geschichte marker]`,
  the inner one of two, or nil."
  [directory]
  (let [{:keys [^File root marker]} (projection/discover directory)
        {:keys [^File work-tree] :as git} (git-above directory)]
    (cond
      (and root (or (nil? git) (nil? work-tree) (.startsWith (.toPath root) (.toPath work-tree)))) [:geschichte marker]
      git [:git git])))

(defn open
  "The project that `directory` is in. Close it when done."
  [directory]
  (let [[kind found] (locate directory)]
    (case kind
      :git (git-project found)
      :geschichte (let [{:keys [config root]} (projection/read-marker found)
                        conn (d/connect config)
                        project (of-directory conn root)]
                    (assoc project :release (fn [] ((:release project)) (d/release conn))))
      (throw (ex-info "neither a Git nor a Geschichte repository (or any parent directory)"
                      {:exit 128 :kind :repository-not-found :directory (str directory)})))))

;; ---------------------------------------------------------------------------
;; Questions

(defn refresh!
  "Bring the index up to date with the files. The questions below do so by
  themselves, unless they are given what this returns: the options with which the
  functions of `geschichte.code` ask about these files. `:unreadable` are those that
  could not be read in full, `{path reason}`."
  [{:keys [conn files read lock committed? object-format object-store]}]
  (if committed?
    (let [{:keys [ref unreadable]} (available/index! conn {:object-store object-store})] {:ref ref :unreadable unreadable})
    (lock (fn []
            (let [{:keys [unreadable]} (available/index-files! conn {:ref worktree :files (files) :read read :object-format object-format})]
              {:ref worktree :read read :unreadable unreadable})))))

(defn- current
  "The options for a question, about the files as they are now. With those that
  `refresh!` returned, it is about these."
  [project opts]
  (if (:ref opts) opts (merge (refresh! project) opts)))

(defn- ask [f]
  (fn ask
    ([project name] (ask project name nil))
    ([{:keys [conn] :as project} name opts] (f conn name (current project opts)))))

(def ^{:arglists '([project name] [project name opts])
       :doc "As `geschichte.code/definitions`, of the files as they are."}
  definitions (ask code/definitions))

(def ^{:arglists '([project name] [project name opts])
       :doc "As `geschichte.code/uses`, of the files as they are."}
  uses (ask code/uses))

(def ^{:arglists '([project name] [project name opts])
       :doc "As `geschichte.code/impact`, of the files as they are."}
  impact (ask code/impact))

(defn unresolved
  "As `geschichte.code/unresolved`, of the files as they are."
  ([project] (unresolved project nil))
  ([{:keys [conn] :as project} opts] (code/unresolved conn (current project opts))))

(defn index-history!
  "Read what the commits of the current branch did, as far as that is not known."
  [{:keys [conn object-store lock index-history!]}]
  (lock (fn []
          (index-history!)
          (available/index! conn {:object-store object-store}))))

(defn unused
  "As `geschichte.code/unused`, of the files as they are. `:since?` reads history."
  ([project] (unused project nil))
  ([{:keys [conn] :as project} {:keys [since?] :as opts}]
   (when since? (index-history! project))
   (code/unused conn (current project opts))))

(defn history
  "As `geschichte.code/history`: the commits that changed a definition."
  [{:keys [conn] :as project} name]
  (index-history! project)
  (code/history @conn name))

(defn- require-commit [{:keys [commit-oid]} revision]
  (or (commit-oid revision)
      (throw (ex-info (str "unknown revision '" revision "'") {:exit 128 :kind :unknown-revision :revision revision}))))

(defn- versions
  "What a `revision` compares, as in `git diff`: a commit with the files as they
  are, `a..b` two commits, and `a...b` the last commit that both have with `b`."
  [{:keys [conn read object-store committed?] :as project} revision {:keys [merge-base?]}]
  (let [[_ left dots right] (re-matches #"(?s)(.*?)(\.\.\.?)(.*)" revision)
        commit #(require-commit project (if (str/blank? %) "HEAD" %))
        base (fn [a b] (or (reachable/merge-base object-store a b)
                           (throw (ex-info "no merge base" {:exit 128 :kind :no-merge-base :revision revision}))))]
    (if dots
      (let [[from to] [(commit left) (commit right)]]
        [(if (or merge-base? (= "..." dots)) (base from to) from) to])
      (let [from (cond
                   ;; Before the first commit there is nothing.
                   (and (= "HEAD" revision) (not ((:commit-oid project) "HEAD"))) nil
                   merge-base? (base (commit revision) (commit "HEAD"))
                   :else (commit revision))]
        [from (if committed? (commit "HEAD") {:files (code/indexed-files @conn worktree) :read read})]))))

(defn changed
  "The definitions that differ from those of a revision, `HEAD` if it is not given,
  as `geschichte.code/changed` returns them: `\"HEAD\"` for what is not committed,
  `\"main\"` for the difference to that branch, `\"v1..v2\"` between two commits.
  `:merge-base?` compares with the last commit that the revision and `HEAD` both have,
  so `\"main\"` then means what was done since the branch left it."
  ([project] (changed project "HEAD"))
  ([project revision] (changed project revision nil))
  ([{:keys [conn object-store committed? files read] :as project} revision opts]
   (let [opts (current project opts)
         [from to] (versions project revision opts)]
     (code/changed conn from to (assoc (dissoc opts :read) :object-store object-store
                                       :readers (if committed?
                                                  (available/readers conn {:object-store object-store})
                                                  (available/readers-of (keys (files)) read)))))))

(defn affected
  "What the changes since a revision, as in `changed`, may affect in the files as
  they are now, as `geschichte.code/affected` returns it: with `:tests?` only tests,
  which are those to run. What may be missing is in the metadata, see `impact` there."
  ([project] (affected project "HEAD"))
  ([project revision] (affected project revision nil))
  ([{:keys [conn] :as project} revision {:keys [tests?] :as opts}]
   (when (str/includes? revision "..")
     (throw (ex-info "what is affected are the files as they are now: name one revision" {:exit 129 :kind :usage :revision revision})))
   (let [opts (current project opts)
         changes (changed project revision opts)]
     (let [rows (code/affected conn changes opts)]
       (if tests? (into (empty rows) (filter (comp code/test-file? :path)) rows) rows)))))
