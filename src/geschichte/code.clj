(ns geschichte.code
  "The Clojure code in a repository as data: definitions, who uses them, and
  how they changed, next to the commits they came from.

  `index!` reads the files of a ref and of its history, and brings the index up
  to date when called again. Each top-level form is stored once, however many
  files and commits contain it. For each commit the index has the forms it
  added and removed; for each indexed ref, the forms its files have now.

  Names are resolved from the source (see `geschichte.code.read`): nothing is
  loaded or evaluated, so code of others can be indexed. That a macro or a
  computed symbol refers to a var goes unnoticed.

  Two optional namespaces build on this: `geschichte.code.embed` finds forms by
  meaning and `geschichte.code.ast` by structure."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.code.read :as read]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.object :as object]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.util HashMap HashSet]))

(defn- attribute [ident type & more]
  (into {:db/ident ident :db/valueType type :db/cardinality :db.cardinality/one} more))

(def schema
  "The attributes of the index. `index!` adds them to a repository."
  (let [identity {:db/unique :db.unique/identity}
        indexed {:db/index true}
        many {:db/cardinality :db.cardinality/many}]
    [;; A top-level form, the same one wherever its text and what its names
     ;; mean are the same.
     (attribute :code.form/hash :db.type/string identity)
     (attribute :code.form/text :db.type/string)
     (attribute :code.form/kind :db.type/keyword)           ; :defn, :ns, :deftest
     (attribute :code.form/name :db.type/string indexed)    ; "merge-base"
     (attribute :code.form/ns :db.type/string indexed)
     ;; "namespace/name" of vars. An `ns` form defines "namespace" and uses
     ;; those it requires.
     (attribute :code.form/defines :db.type/string many indexed)
     (attribute :code.form/uses :db.type/string many indexed)
     (attribute :code.form/keywords :db.type/keyword many indexed) ; qualified only

     ;; A file as it is at an indexed ref.
     (attribute :code.file/id :db.type/string identity)     ; "refs/heads/main:src/a.clj"
     (attribute :code.file/ref :db.type/ref)
     (attribute :code.file/path :db.type/string indexed)
     (attribute :code.file/blob :db.type/string)
     (attribute :code.file/ns :db.type/string indexed)
     (attribute :code.file/forms :db.type/ref many)
     (attribute :code.file/error :db.type/string)           ; why it could not be read
     (attribute :code.ref/name :db.type/string identity)
     (attribute :code.ref/commit :db.type/ref)

     ;; What a commit did to a file. Forms a merge took over from one of its
     ;; parents are not changes.
     (attribute :code.change/id :db.type/string identity)   ; "<commit oid>:src/a.clj"
     (attribute :code.change/commit :db.type/ref)
     (attribute :code.change/path :db.type/string)
     (attribute :code.change/added :db.type/ref many)
     (attribute :code.change/removed :db.type/ref many)
     ;; Set on a commit when the changes of it and all its ancestors are stored.
     (attribute :code.commit/indexed :db.type/boolean)]))

(def ^:private max-file-bytes
  "Larger files are generated or data, and are not read."
  (* 1024 1024))

;; ---------------------------------------------------------------------------
;; Forms

(defn- form-entity [{:keys [text kind name ns defines uses keywords]}]
  (let [identity (pr-str [ns text (sort defines) (sort uses) (sort keywords)])]
    (cond-> {:code.form/hash (object/object-id :blob (object/utf8 identity))
             :code.form/text text}
      kind (assoc :code.form/kind kind)
      name (assoc :code.form/name name)
      ns (assoc :code.form/ns ns)
      (seq defines) (assoc :code.form/defines (vec defines))
      (seq uses) (assoc :code.form/uses (vec uses))
      ;; Datahike takes two keywords like [:user/id :user/name] for a lookup
      ;; ref when the first is a unique attribute, so pairs are made longer.
      (seq keywords) (assoc :code.form/keywords (cond-> (vec keywords)
                                                  (= 2 (count keywords))
                                                  (conj (first keywords)))))))

(defn- read-blob [object-store path oid]
  (let [^bytes payload (store/read-payload object-store oid)]
    (if (> (alength payload) max-file-bytes)
      {:error "Too large"}
      (read/file path (String. payload "UTF-8")))))

(defn- file-reader
  "A function of a path and a blob that returns `{:ns :error :hashes}`, and
  gives forms it has not seen before to `new-form!`."
  [object-store new-form!]
  (let [known (HashMap.)
        seen (HashSet.)]
    (fn [path oid]
      (let [id [oid (read/extension path)]]
        (or (.get known id)
            (let [{:keys [forms] :as file} (read-blob object-store path oid)
                  entities (mapv form-entity forms)
                  result (assoc (select-keys file [:ns :error])
                                :hashes (into #{} (map :code.form/hash) entities))]
              (doseq [{:code.form/keys [hash] :as entity} entities]
                (when (.add seen hash) (new-form! entity)))
              (.put known id result)
              result))))))

(defn- form-refs [hashes]
  (mapv (fn [hash] [:code.form/hash hash]) hashes))

;; ---------------------------------------------------------------------------
;; Trees

(defn- entries [object-store tree]
  (if tree
    (into {} (map (juxt :name identity)) (object/parse-tree (store/read-payload object-store tree)))
    {}))

(defn- changed-files
  "`{path [old-blob new-blob]}` of the Clojure files that differ between two
  trees. Either may be nil."
  ([object-store old new] (changed-files object-store old new ""))
  ([object-store old new prefix]
   (if (= old new)
     {}
     (let [old-entries (entries object-store old)
           new-entries (entries object-store new)
           oid-if (fn [entry directory?]
                    (when (and entry (= directory? (= "40000" (:mode entry)))
                               ;; Links and submodules have no code in them.
                               (not (#{"120000" "160000"} (:mode entry))))
                      (:oid entry)))]
       (reduce
        (fn [found name]
          (let [before (old-entries name) after (new-entries name)
                path (str prefix name)
                directories [(oid-if before true) (oid-if after true)]
                files [(oid-if before false) (oid-if after false)]]
            (cond-> found
              (not= (first directories) (second directories))
              (into (changed-files object-store (first directories) (second directories)
                                   (str path "/")))
              (and (not= (first files) (second files)) (read/clojure-file? path))
              (assoc path files))))
        {} (into (set (keys old-entries)) (keys new-entries)))))))

;; ---------------------------------------------------------------------------
;; History

(defn- commits-to-index
  "The commits up to `tip` that are not indexed yet, ancestors first."
  [db object-store tip]
  (let [indexed? (fn [oid]
                   (some->> (d/datoms db :avet :geschichte.commit/git-oid oid) first :e
                            (#(d/datoms db :eavt % :code.commit/indexed)) seq))
        seen (HashSet.)]
    (loop [stack [[tip nil]] found []]
      (if-let [[oid commit] (peek stack)]
        (cond
          commit (recur (pop stack) (conj found commit))
          (or (not (.add seen oid)) (indexed? oid)) (recur (pop stack) found)
          :else
          (let [commit (reachable/commit object-store oid)]
            (recur (into (conj (pop stack) [oid commit])
                         (map #(vector % nil))
                         (:parents commit))
                   found)))
        found))))

(defn- commit-changes
  "What `commit` did, as `[path added removed]` with form hashes."
  [object-store read! {:keys [tree parents]}]
  (let [changes (mapv #(changed-files object-store (:tree (reachable/commit object-store %)) tree)
                      parents)
        [change & others] (if (seq changes) changes [(changed-files object-store nil tree)])
        hashes (fn [path oid] (if oid (:hashes (read! path oid)) #{}))]
    (for [[path [old new]] (sort-by key change)
          ;; A file that is the same in any parent was taken over from it.
          :when (every? #(contains? % path) others)
          :let [now (hashes path new)
                before (cons (hashes path old)
                             (map #(hashes path (first (get % path))) others))
                added (reduce #(reduce disj %1 %2) now before)
                removed (reduce disj (reduce #(into #{} (filter %2) %1) before) now)]
          :when (or (seq added) (seq removed))]
      [path added removed])))

(defn- index-history! [conn object-store commits]
  (let [forms (volatile! [])
        read! (file-reader object-store #(vswap! forms conj %))
        write! (fn [tx] (when (seq tx) (d/transact conn tx)))
        size #(+ 1 (count (:code.change/added %)) (count (:code.change/removed %)))]
    (loop [commits commits tx [] pending 0]
      (if-let [{:keys [oid] :as commit} (first commits)]
        (let [changes (mapv (fn [[path added removed]]
                              (cond-> {:code.change/id (str oid ":" path)
                                       :code.change/commit [:geschichte.commit/git-oid oid]
                                       :code.change/path path}
                                (seq added) (assoc :code.change/added (form-refs added))
                                (seq removed) (assoc :code.change/removed (form-refs removed))))
                            (commit-changes object-store read! commit))
              tx (-> tx (into changes)
                     (conj {:geschichte.commit/git-oid oid :code.commit/indexed true}))
              pending (+ pending 1 (reduce + (map size changes)))]
          (if (> (+ pending (* 10 (count @forms))) 20000)
            ;; Forms come first, for the changes to refer to them.
            (do (write! @forms) (vreset! forms []) (write! tx) (recur (rest commits) [] 0))
            (recur (rest commits) tx pending)))
        (do (write! @forms) (write! tx))))))

;; ---------------------------------------------------------------------------
;; The files at a ref

(defn- files-at [db ref-name]
  (into {}
        (map (fn [[path blob]] [path blob]))
        (d/q '[:find ?path ?blob :in $ ?name
               :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
               [?file :code.file/path ?path] [?file :code.file/blob ?blob]]
             db ref-name)))

(defn- index-files!
  "Make the files stored for `ref-name` those of the commit `tip`, at once."
  [conn object-store ref-name tip]
  (let [db @conn
        stored (files-at db ref-name)
        current (into {} (map (fn [[path [_ oid]]] [path oid]))
                      (changed-files object-store nil (:tree (reachable/commit object-store tip))))
        forms (volatile! [])
        read! (file-reader object-store #(vswap! forms conj %))
        id #(str ref-name ":" %)
        replace-file
        (fn [[path oid]]
          (let [{:keys [ns error hashes]} (read! path oid)
                old (when (stored path)
                      (d/pull db [:db/id :code.file/ns :code.file/error
                                  {[:code.file/forms :limit nil] [:db/id :code.form/hash]}]
                              [:code.file/id (id path)]))
                old-hashes (into #{} (map :code.form/hash) (:code.file/forms old))]
            (concat
             (for [{:keys [:db/id :code.form/hash]} (:code.file/forms old)
                   :when (not (hashes hash))]
               [:db/retract (:db/id old) :code.file/forms id])
             (for [[attribute value] {:code.file/ns ns :code.file/error error}
                   :when (and (nil? value) (get old attribute))]
               [:db/retract (:db/id old) attribute (get old attribute)])
             [(cond-> {:code.file/id (id path)
                       :code.file/ref [:code.ref/name ref-name]
                       :code.file/path path
                       :code.file/blob oid
                       :code.file/forms (form-refs (remove old-hashes hashes))}
                ns (assoc :code.file/ns ns)
                error (assoc :code.file/error error))])))
        tx (into (vec (for [path (keys stored) :when (not (current path))]
                        [:db/retractEntity [:code.file/id (id path)]]))
                 (mapcat replace-file)
                 (remove (fn [[path oid]] (= oid (stored path))) current))]
    (d/transact conn (conj @forms {:code.ref/name ref-name}))
    (d/transact conn (conj tx {:code.ref/name ref-name
                               :code.ref/commit [:geschichte.commit/git-oid tip]}))))

(defn- indexed-commit
  "The OID of the commit whose files are stored for `ref-name`."
  [db ref-name]
  (d/q '[:find ?oid . :in $ ?name
         :where [?ref :code.ref/name ?name] [?ref :code.ref/commit ?commit]
         [?commit :geschichte.commit/git-oid ?oid]]
       db ref-name))

(defn unreadable
  "`{path reason}` of the files at `ref-name` that could not be read in full."
  [db ref-name]
  (into {} (d/q '[:find ?path ?error :in $ ?name
                  :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
                  [?file :code.file/error ?error] [?file :code.file/path ?path]]
                db ref-name)))

(defn- index-ref! [conn {:keys [ref object-store]}]
  (let [ref (or ref (repo/current-ref conn))]
    (when-not (contains? (d/schema @conn) :code.commit/indexed)
      (d/transact conn schema))
    (store/with-store
      (or object-store conn)
      (fn [object-store]
        (let [target (get-in (ls-refs/served-refs object-store #{ref}) [ref :oid])
              tip (first (reachable/commit-oids object-store (when target [target])))]
          (if-not tip
            (let [db @conn
                  entity (:db/id (d/entity db [:code.ref/name ref]))]
              (when entity
                (d/transact conn (into [[:db/retractEntity entity]]
                                       (map #(vector :db/retractEntity [:code.file/id (str ref ":" %)]))
                                       (keys (files-at db ref)))))
              {:ref ref :commit nil :commits 0 :unreadable {}})
            (let [commits (commits-to-index @conn object-store tip)]
              ;; The newest first: they record their ancestors with them.
              (doseq [{:keys [oid]} (rseq commits)]
                (checkout/record-history! conn oid {:object-store object-store
                                                    :history-materialization-limit
                                                    Long/MAX_VALUE}))
              (index-history! conn object-store commits)
              (when-not (= tip (indexed-commit @conn ref))
                (index-files! conn object-store ref tip))
              {:ref ref :commit tip :commits (count commits)
               :unreadable (unreadable @conn ref)})))))))

(defn index!
  "Index the Clojure code at a ref of the repository `conn` and in its history,
  or bring that index up to date. Returns the `:ref`, its `:commit` as a Git
  OID, how many `:commits` were new, and the `:unreadable` files with reasons.

  Only new commits are read, so this can follow every commit or push. An
  interrupted run continues where it stopped. Processes sharing a repository
  should not index the same ref at the same time. A branch or tag that is gone is
  removed from the index; what its commits did stays.

  Options:
    :ref           full name of a branch or tag; the current branch by default
    :object-store  an open `geschichte.git.store` to read with"
  ([conn] (index! conn nil))
  ([conn opts] (locking conn (index-ref! conn opts))))

;; ---------------------------------------------------------------------------
;; Questions

(defn- locate
  "Add the `:line` of each form to `rows` with a `:path`, `:blob` and `:text`."
  [conn object-store rows]
  (store/with-store
    (or object-store conn)
    (fn [object-store]
      (into []
            (mapcat (fn [[[path blob] rows]]
                      (let [text (String. ^bytes (store/read-payload object-store blob) "UTF-8")
                            lines (reduce (fn [lines {:keys [text line]}] (update lines text #(or % line)))
                                          {} (read/slices text))]
                        (map #(-> % (assoc :line (lines (:text %))) (dissoc :blob)) rows))))
            (group-by (juxt :path :blob) rows)))))

(defn- forms-with [conn attribute value {:keys [ref object-store]}]
  (->> (d/q '[:find ?path ?blob (pull ?form [:code.form/kind :code.form/name :code.form/ns
                                             :code.form/text
                                             [:code.form/defines :limit nil]])
              :in $ ?name ?attribute ?value
              :where [?form ?attribute ?value]
              [?file :code.file/forms ?form]
              [?file :code.file/ref ?ref] [?ref :code.ref/name ?name]
              [?file :code.file/path ?path] [?file :code.file/blob ?blob]]
            @conn (or ref (repo/current-ref conn)) attribute value)
       (map (fn [[path blob {:code.form/keys [kind name ns text defines]}]]
              {:path path :blob blob :kind kind :name name :ns ns :text text
               :defines (vec (sort defines))}))
       (locate conn object-store)
       (sort-by (juxt :path :line))
       vec))

(defn definitions
  "Where `var` (\"namespace/name\", or a namespace) is defined at an indexed ref:
  maps with `:path`, `:line`, `:kind`, `:name`, `:ns`, `:text` and all that the
  form `:defines`.
  Options are `:ref` and `:object-store` as in `index!`."
  ([conn var] (definitions conn var nil))
  ([conn var opts] (forms-with conn :code.form/defines (str var) opts)))

(defn uses
  "The top-level forms that refer to `var` (\"namespace/name\", a namespace that
  is required, or a qualified keyword) at an indexed ref, as in `definitions`."
  ([conn var] (uses conn var nil))
  ([conn var opts]
   (if (keyword? var)
     (forms-with conn :code.form/keywords var opts)
     (forms-with conn :code.form/uses (str var) opts))))

(defn history
  "The commits that changed the definition of `var` (\"namespace/name\"), a
  commit after its ancestors: maps with `:commit` (Git OID), `:time`, `:author`, `:message`, `:path`,
  and the text `:before` and `:after`, where nil says that it did not exist."
  [db var]
  (let [changes (fn [attribute]
                  (into {} (d/q '[:find ?change ?text :in $ ?attribute ?var
                                  :where [?form :code.form/defines ?var]
                                  [?change ?attribute ?form] [?form :code.form/text ?text]]
                                db attribute (str var))))
        before (changes :code.change/removed)
        after (changes :code.change/added)]
    (->> (into (set (keys before)) (keys after))
         (d/pull-many db [:db/id :code.change/path
                          {:code.change/commit
                           [:geschichte.commit/git-oid :geschichte.commit/time
                            :geschichte.commit/author :geschichte.commit/message]}])
         (map (fn [{:keys [db/id code.change/path code.change/commit]}]
                (let [{:geschichte.commit/keys [git-oid time author message]} commit]
                  {:id id :commit git-oid :time time :author author :message message :path path
                   :before (before id) :after (after id)})))
         ;; Only what its names mean changed, not the definition.
         (remove (fn [{:keys [before after]}] (= before after)))
         ;; `index!` stores what a commit did after what its ancestors did.
         ;; Times don't tell: a rebase keeps those of the authors.
         (sort-by :id)
         (mapv #(dissoc % :id)))))
