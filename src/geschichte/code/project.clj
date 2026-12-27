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
            [geschichte.code.checks :as checks]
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
            [geschichte.repo :as repo]
            [lesart.clojure :as clojure])
  (:import [java.io Closeable File]
           [java.lang.ref SoftReference]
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
     {:root work-tree :conn conn :object-store object-store :lock lock :programs (atom [])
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
     (merge {:conn conn :object-store object-store :lock (fn [f] (f)) :index-history! (fn []) :programs (atom [])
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

(defn of-files
  "The project of files that are anywhere, such as in a filesystem of one's own:

    :files     a function that returns `{path id}` of all of them, where a file has
               another id, a string, when it is another one
    :read      a function of a path that returns the bytes of the file, nil if it is gone
    :revision  a function of what `changed` calls a revision, that returns
               `{:files :read}` of that version, `:files` with ids of the same kind, or
               nil if there is none by that name. Without it nothing can be compared

  Its index is in memory, until the project is closed, and nothing is written
  anywhere else. It has no history, and versions have nothing in common that
  `:merge-base?` or `a...b` could find."
  [{:keys [files read revision root]}]
  (let [config (assoc (projection/default-config)
                      :store {:backend :memory :id (random-uuid)} :keep-history? false :commit-graph? false)
        _ (d/create-database config)
        conn (d/connect config)]
    (try
      (repo/init! conn)
      (code/install! conn)
      (let [monitor (Object.)
            project (of-connection conn {:root (or root "files") :files files :read read
                                         :lock (fn [f] (locking monitor (f)))
                                         :commit-oid (or revision (constantly nil))
                                         :now #(hash-map :files (files) :read read)
                                         :index-history! #(throw (ex-info "these files have no history" {:exit 128 :kind :no-history}))})]
        (assoc project :release (fn [] ((:release project)) (d/release conn) (d/delete-database config))))
      (catch Throwable e (d/release conn) (d/delete-database config) (throw e)))))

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

(defn- up-to-date!
  "What is known of the files from the index, for questions that read them on their own."
  [{:keys [now] :as project}]
  (when-not now (refresh! project)))

(defn- about [f]
  (fn asked
    ([project name] (asked project name nil))
    ([{:keys [conn] :as project} name opts] (f conn name (current project opts)))))

(def ^{:arglists '([project name] [project name opts])
       :doc "As `geschichte.code/definitions`, of the files as they are."}
  definitions (about code/definitions))

(def ^{:arglists '([project name] [project name opts])
       :doc "As `geschichte.code/uses`, of the files as they are."}
  uses (about code/uses))

(def ^{:arglists '([project name] [project name opts])
       :doc "As `geschichte.code/impact`, of the files as they are."}
  impact (about code/impact))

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

(defn- as-now
  "The version of the files as they are, see `versions`."
  [{:keys [conn read committed? now] :as project}]
  (cond committed? (require-commit project "HEAD")
        now (now)
        :else {:files (code/indexed-files @conn worktree) :read read}))

(defn- versions
  "What a `revision` compares, as in `git diff`: a commit with the files as they
  are, `a..b` two commits, and `a...b` the last commit that both have with `b`."
  [{:keys [object-store now] :as project} revision {:keys [merge-base?]}]
  (let [[_ left dots right] (re-matches #"(?s)(.*?)(\.\.\.?)(.*)" revision)
        commit #(require-commit project (if (str/blank? %) "HEAD" %))
        base (fn [a b] (or (when-not now (reachable/merge-base object-store a b))
                           (throw (ex-info "no merge base" {:exit 128 :kind :no-merge-base :revision revision}))))]
    (if dots
      (let [[from to] [(commit left) (commit right)]]
        [(if (or merge-base? (= "..." dots)) (base from to) from) to])
      (let [from (cond
                   ;; Before the first commit there is nothing.
                   (and (= "HEAD" revision) (not ((:commit-oid project) "HEAD"))) nil
                   merge-base? (base (commit revision) (commit "HEAD"))
                   :else (commit revision))]
        [from (as-now project)]))))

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

;; ---------------------------------------------------------------------------
;; What values do in Clojure code

(defn- files-in
  "`{path blob}` of the files in a version, as `versions` returns it, that are `wanted?`."
  [{:keys [object-store]} version wanted?]
  (if (map? version)
    (into {} (filter (comp wanted? key)) (:files version))
    (update-vals (code/changed-files object-store wanted? nil (when version (:tree (reachable/commit object-store version)))) second)))

(def ^:private longest
  "Larger files are data, and the index does not read them either."
  (* 1024 1024))

(defn- text
  "Of a file that is a `blob` in a version, or nil. `:too-large` for one that is."
  [{:keys [object-store]} version path blob]
  (let [stored (when (and blob (not (map? version))) (get (store/locate object-store [blob]) blob))]
    (if (and stored (< (long longest) (long (store/stored-size object-store stored))))
      :too-large
      (when-let [^bytes payload (cond (map? version) ((:read version) path)
                                      blob (store/read-payload object-store blob))]
        (if (< (long longest) (alength payload)) :too-large (String. payload "UTF-8"))))))

(defn- text-at [project version path]
  (let [found (text project version path (when-not (map? version) (get (files-in project version #(= path %)) path)))]
    (when-not (= :too-large found) found)))

(defn- kept
  "What `f` returns for `key`. That takes a while for large projects, so the last two
  are kept, two versions of one, as long as there is memory."
  [{:keys [programs]} key f]
  (locking programs
    (let [found (or (some (fn [[k ^SoftReference program]] (when (= key k) (.get program))) @programs) (f))]
      (swap! programs #(vec (take 2 (cons [key (SoftReference. found)] (remove (comp #{key} first) %)))))
      found)))

(defn- texts
  "`[path text]` of `files`, `{path blob}`, and in the metadata as `:unread` those that
  are too large."
  [project version files]
  (let [most (:most-bytes checks/*limits*)]
    (loop [[[path blob] & more :as files] (sort-by first files) found [] unread [] size 0]
      (cond
        (empty? files) (with-meta found {:unread unread})
        (and most (< (long most) size)) (checks/too-much! (str "there are more than " most " characters of code"))
        :else (let [text (text project version path blob)]
                (cond (nil? text) (recur more found unread size)
                      (= :too-large text) (recur more found (conj unread {:path path :message "Larger than 1 MB"}) size)
                      :else (recur more (conj found [path text]) unread (+ size (count text)))))))))

(defn- analysed
  "The `geschichte.code.checks/program` of a version."
  [project {:keys [options] :as settings} version]
  (let [files (files-in project version clojure/clojure-file?)]
    (kept project [files options] #(let [texts (texts project version files)] (checks/program settings texts (:unread (meta texts)))))))

(defn- of-python [name]
  (let [f (symbol "geschichte.code.python" name)]
    (or (available/optional f)
        (throw (ex-info "for Python the library org.replikativ/lesart is needed with all its dependencies" {:exit 128 :kind :no-python})))))

(defn- python-program [project version]
  (let [files (files-in project version (of-python "python-file?"))
        ;; They say where packages begin.
        paths (filter (of-python "settings-file?") (if (map? version) (keys ((:files project))) (keys (files-in project version (constantly true)))))]
    (kept project [:python files (sort paths)] #((of-python "program") paths (texts project version files)))))

(defn- settings
  "Of a version. Tests are half of many projects, but what moves in them is seldom asked for:
  unless `:tests?` only their names count."
  [project version {:keys [tests?]}]
  (cond-> (checks/settings (text-at project version checks/settings-file) (keys (some-> (available/optional 'geschichte.code.python/checks) deref)))
    (not tests?) (assoc-in [:options :names-only] code/test-file?)))

(defn program
  "The Clojure code as a database of what calls what and where values go, for
  queries of one's own with `lesart.clojure.checks/rules`. What there is to ask for is
  in the documentation of lesart about Clojure. Tests are in it by their names only,
  unless `:tests?`."
  ([project] (program project nil))
  ([project opts]
   (up-to-date! project)
   (let [now (as-now project)]
     (analysed project (settings project now opts) now))))

(defn facts
  "What a query for `ask` can find in the Clojure file at `path`, as
  `[entity attribute value]`, see `lesart.clojure.checks/facts`."
  [project path]
  (when-not (clojure/clojure-file? path)
    (throw (ex-info (str "'" path "' is no Clojure file") {:exit 128 :kind :no-clojure :path path})))
  (up-to-date! project)
  (let [now (as-now project)]
    (checks/facts (settings project now {:tests? true}) path
                  (or (text-at project now path) (throw (ex-info (str "no file '" path "'") {:exit 1 :kind :no-file :path path}))))))

(def questions
  "Those that `ask` answers by their names: what each is about, and what it takes."
  checks/questions)

(defn checks
  "The checks for this project by name, its own as well, or those of Python code."
  ([project] (checks project nil))
  ([project {:keys [python?]}]
   (up-to-date! project)
   (let [{:keys [checks without]} (settings project (as-now project) nil)]
     (if python? (apply dissoc @(of-python "checks") without) checks))))

(defn python-questions
  "As `questions`, about Python code."
  []
  @(of-python "questions"))

(defn- how-read
  "What to know about answers from a `program`, for their metadata, and about the one
  `before` if they compare two: what was not read there seems to be new."
  [program & [before]]
  (let [unread (checks/unread program)]
    {:light? (boolean (some checks/light? (remove nil? [program before])))
     :unread (into unread (map #(assoc % :before? true)) (some-> before checks/unread))}))

(defn- unread-python [{:keys [unreadable]}]
  {:unread (vec (for [[path reason] (sort-by key unreadable) :when ((of-python "python-file?") path)] {:path path :message (str reason)}))})

(defn ^:no-doc ask-version [project settings version question inputs]
  (let [program (analysed project settings version)]
    (with-meta (checks/answers program question inputs) (how-read program))))

(defn ask
  "Answers a question about what the Clojure code does: one of
  `questions` by its name, or a query with `:in $ %` and more
  `inputs`. For instance

    (ask project :affected \"app.core/start\")
    (ask project :key-reads \":user/name\")
    (ask project '[:find ?code :in $ % ?name :where …] [\"app.core/start\"])

  Tests do not count, unless `:tests?`; for those that a change affects see
  `affected`. With `:python? true` it is about Python, with the questions of
  `geschichte.code.python`: `:callers`, `:callees` and `:affected`, as in
  `(ask project :callers \"shop.store.find\" {:python? true})`. Experimental."
  ([project question] (ask project question nil))
  ([project question inputs] (ask project question inputs nil))
  ([project question inputs {:keys [python?] :as opts}]
   ;; Before all is read for nothing.
   (when-not python? (checks/require-question! question inputs))
   (let [inputs (if (or (nil? inputs) (sequential? inputs)) inputs [inputs])]
     (if python?
       (let [read (refresh! project)]
         (with-meta ((of-python "answers") (python-program project (as-now project)) question (first inputs))
           (unread-python read)))
       (do (up-to-date! project)
           (let [now (as-now project)]
             (ask-version project (settings project now opts) now question inputs)))))))

(defn- new-findings
  "What `found` returns for the version `now`, but not for the one `before` unless that is
  `:none`, or they have the same `files`."
  [found files before now {:keys [tests?]}]
  (let [in-test? (fn [{:keys [path from]}] (some #(some-> % code/test-file?) [path (:path from)]))
        found #(cond->> (found %) (not tests?) (into [] (remove in-test?)))]
    (cond
      (= :none before) (found now)
      (= (files before) (files now)) []
      :else (let [before (found before)] (vec (checks/added before (found now)))))))

(defn ^:no-doc check-versions [project settings before now opts]
  (let [programs (volatile! nil)
        found (fn [version]
                (let [program (analysed project settings version)]
                  ;; That of `now` is the last one.
                  (vswap! programs conj program)
                  (checks/findings settings program)))
        findings (new-findings found #(files-in project % clojure/clojure-file?) before now opts)]
    ;; If nothing differs, no program was looked at.
    (with-meta findings (some->> @programs (apply how-read)))))

(defn check
  "What the checks find in the Clojure code: maps with the `:check`, its `:path`,
  `:line` and `:code`, see `lesart.clojure.checks/run`. With a revision, as in
  `changed`, only what was not there before. What is found in tests, or comes
  from them, is left out unless `:tests?`.

  The file `lesart.edn` in the project can have checks of its own and says which
  others it does not want, see `lesart.clojure.checks/project`. Throws if one of its own
  does not do what its examples say. For what the checks are about see `:about` in the
  `:checks` in the metadata. `:light?` there tells that the program was too much for the
  exact rules, see `lesart.clojure.rules/light`, and `:unread` has the places that could
  not be read, with `:before?` for those of the revision. So does the metadata of what
  `ask` returns. Neither is there if no file differs from the revision.

  With `:python? true` it is about Python instead, with the checks of
  `geschichte.code.python`, of which `lesart.edn` can leave some out. Experimental."
  ([project] (check project nil))
  ([project revision] (check project revision nil))
  ([project revision {:keys [python?] :as opts}]
   (when (and (:merge-base? opts) (nil? revision))
     (throw (ex-info "name the revision to compare with, as in: main" {:exit 129 :kind :usage})))
   (let [read (if python? (refresh! project) (up-to-date! project))
         [before now] (if revision (versions project revision opts) [:none (as-now project)])]
     (if python?
       (let [checks (apply dissoc @(of-python "checks") (:without (settings project now nil)))
             python-file? (of-python "python-file?")]
         (with-meta (new-findings #(filterv (comp checks :check) ((of-python "findings") (python-program project %)))
                                  #(files-in project % python-file?) before now opts)
           (assoc (unread-python read) :checks checks)))
       (let [settings (doto (settings project now opts) checks/require-examples!)]
         (vary-meta (check-versions project settings before now opts) merge (select-keys settings [:checks])))))))

(defn ^:no-doc shared
  "What `of-commit` needs beside the object store, for as many repositories as one
  likes."
  []
  (atom []))

(defn ^:no-doc of-commit
  "A project and its settings for `check-versions` and `ask-version`, for a server. The
  settings are without checks of its own: they come from somebody else and can take
  any time."
  [object-store shared commit opts]
  (let [project {:object-store object-store :programs shared}
        {:keys [own] :as settings} (settings project commit opts)]
    {:project project :settings (-> settings (update :checks #(apply dissoc % (keys own))) (update :parameters #(apply dissoc % (keys own))))}))
