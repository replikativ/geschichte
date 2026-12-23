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

  Other files than Clojure ones are indexed the same way when a reader for them
  is given, such as `geschichte.code.office/reader` (see `clojure` for what a
  reader is). `diff` compares two versions of a file and needs no index.

  Two optional namespaces build on this: `geschichte.code.embed` finds forms by
  meaning and `geschichte.code.ast` by structure."
  (:require [clojure.set :as set]
            [clojure.string :as str]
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
     (attribute :code.file/reader :db.type/string)          ; "office/1"
     (attribute :code.ref/name :db.type/string identity)
     (attribute :code.ref/commit :db.type/ref)
     (attribute :code.ref/readers :db.type/string many)     ; whose files are those of the commit

     ;; What a commit did to a file. Forms a merge took over from one of its
     ;; parents are not changes.
     (attribute :code.change/id :db.type/string identity)   ; "<commit oid>:src/a.clj"
     (attribute :code.change/commit :db.type/ref)
     (attribute :code.change/path :db.type/string)
     (attribute :code.change/added :db.type/ref many)
     (attribute :code.change/removed :db.type/ref many)
     ;; The readers for which the changes of a commit and all its ancestors are
     ;; stored. Before there were others, `:code.commit/indexed` said so of
     ;; "clojure/1".
     (attribute :code.commit/readers :db.type/string many)
     (attribute :code.commit/indexed :db.type/boolean)]))

;; ---------------------------------------------------------------------------
;; Readers

(def clojure
  "The reader of Clojure files. A reader is a map with

    :name        a keyword, unique among readers
    :version     a number to raise when it reads the same file differently: the
                 index then reads the files again
    :extensions  of its files, in lower case: #{\"clj\"}. No two readers
                 used together may share one.
    :max-bytes   of a file; larger ones are not read (default 1 MB)
    :read        a pure function of a path and the bytes of a file. Returns
                 `:forms`, the `:ns` they are in, and an `:error` when it could
                 not read (all of) the file.

  A form has a `:text` and optionally `:kind`, `:name`, `:ns`, `:keywords`, and
  sets of strings: the names it `:defines` and `:uses`. A name should be unique
  in a repository, like \"namespace/name\" or \"path#section\".

  For `diff`, a reader may return `:parts`, a map from what else is in the file
  to a digest, and have a function `:touches?` of a used name and a set of
  defined ones, for names that stand for several, like a range of cells. When
  names are positions, like \"Sheet1!B5\", it may also have

    :moves   a function of the forms of an old and a new version, that returns
             data on what moved between them, nil for nothing
    :follow  a function of such data, that returns one of an old form: the form
             as it reads after that. When it has another name, `:was` is the one
             it had; it is `:gone` if it no longer is there, and `:broken` if
             something that it uses is not."
  {:name :clojure :version 1 :extensions read/extensions
   :read (fn [path ^bytes payload] (read/file path (String. payload "UTF-8")))})

(def ^:private default-max-bytes
  "Larger files are generated or data."
  (* 1024 1024))

(defn- tag [{:keys [name version]}] (str (clojure.core/name name) "/" version))

(defn- by-extension [readers]
  (reduce (fn [found [extension reader]]
            (when-let [other (found extension)]
              (throw (ex-info (str "Two readers for ." extension " files")
                              {:type ::ambiguous-readers :readers [(:name other) (:name reader)]})))
            (assoc found extension reader))
          {} (for [reader readers extension (:extensions reader)] [extension reader])))

(defn- options->readers [{:keys [readers]}] (by-extension (or readers [clojure])))
(defn- reader-for [readers path] (readers (read/extension path)))
(defn- tags [readers] (into #{} (map tag) (vals readers)))

(defn- read-file [{:keys [max-bytes read]} path ^bytes payload]
  (if (> (alength payload) (or max-bytes default-max-bytes))
    {:error "Too large"}
    (try (read path payload)
         (catch Exception e {:error (or (ex-message e) (str (class e)))})
         (catch StackOverflowError _ {:error "Nested too deeply"}))))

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

(defn- file-reader
  "A function of a path and a blob that returns `{:ns :error :hashes}`, and
  gives forms it has not seen before to `new-form!`."
  [object-store readers new-form!]
  (let [known (HashMap.)
        seen (HashSet.)]
    (fn [path oid]
      ;; Clojure forms do not depend on the path. Others are named by it.
      (let [reader (reader-for readers path)
            id [oid (if (= :clojure (:name reader)) (read/extension path) path)]]
        (or (.get known id)
            (let [{:keys [forms] :as file} (read-file reader path (store/read-payload object-store oid))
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
  "`{path [old-blob new-blob]}` of the files that differ between two trees and
  whose path is `wanted?`. Either tree may be nil."
  ([object-store wanted? old new] (changed-files object-store wanted? old new ""))
  ([object-store wanted? old new prefix]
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
              (into (changed-files object-store wanted? (first directories)
                                   (second directories) (str path "/")))
              (and (not= (first files) (second files)) (wanted? path))
              (assoc path files))))
        {} (into (set (keys old-entries)) (keys new-entries)))))))

;; ---------------------------------------------------------------------------
;; History

(defn- commit-readers
  "The tags of the readers for which a commit and its ancestors are indexed."
  [db entity]
  (cond-> (into #{} (map :v) (d/datoms db :eavt entity :code.commit/readers))
    (seq (d/datoms db :eavt entity :code.commit/indexed)) (conj "clojure/1")))

(defn- commits-to-index
  "The commits up to `tip` that are not indexed yet for all `readers`,
  ancestors first."
  [db object-store readers tip]
  (let [wanted (tags readers)
        indexed? (fn [oid]
                   (when-let [entity (:e (first (d/datoms db :avet :geschichte.commit/git-oid oid)))]
                     (every? (commit-readers db entity) wanted)))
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
  [object-store wanted? read! {:keys [tree parents]}]
  (let [changes (mapv #(changed-files object-store wanted?
                                      (:tree (reachable/commit object-store %)) tree)
                      parents)
        [change & others] (if (seq changes) changes [(changed-files object-store wanted? nil tree)])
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

(defn- change-entity [id commit [path added removed]]
  (cond-> {:code.change/id id :code.change/commit commit :code.change/path path}
    (seq added) (assoc :code.change/added (form-refs added))
    (seq removed) (assoc :code.change/removed (form-refs removed))))

(defn- outdated-changes
  "Retracts what other versions of `readers` found in a commit."
  [db readers entity]
  (let [names (into #{} (map (comp name :name)) (vals readers))
        versions (filter #(names (first (str/split % #"/"))) (commit-readers db entity))]
    (when (seq versions)
      (concat
       (for [version versions] [:db/retract entity :code.commit/readers version])
       (when (some #{"clojure/1"} versions) [[:db/retract entity :code.commit/indexed true]])
       (for [{:keys [e]} (d/datoms db :avet :code.change/commit entity)
             :when (reader-for readers (:code.change/path (d/entity db e)))]
         [:db/retractEntity e])))))

(defn- index-history! [conn object-store readers commits]
  (let [db @conn
        forms (volatile! [])
        read! (file-reader object-store readers #(vswap! forms conj %))
        write! (fn [tx] (when (seq tx) (d/transact conn tx)))
        size #(+ 1 (count (:code.change/added %)) (count (:code.change/removed %)))]
    (loop [commits commits tx [] pending 0]
      (if-let [{:keys [oid] :as commit} (first commits)]
        (let [entity (:e (first (d/datoms db :avet :geschichte.commit/git-oid oid)))
              done (commit-readers db entity)
              readers (into {} (remove (comp done tag val)) readers)
              changes (mapv (fn [[path :as change]]
                              (change-entity (str oid ":" path) [:geschichte.commit/git-oid oid] change))
                            (commit-changes object-store #(reader-for readers %) read! commit))
              tx (-> tx
                     (into (outdated-changes db readers entity))
                     (into changes)
                     (conj {:geschichte.commit/git-oid oid :code.commit/readers (vec (tags readers))}))
              pending (+ pending 1 (reduce + (map size changes)))]
          (if (> (+ pending (* 10 (count @forms))) 20000)
            ;; Forms come first, for the changes to refer to them.
            (do (write! @forms) (vreset! forms []) (write! tx) (recur (rest commits) [] 0))
            (recur (rest commits) tx pending)))
        (do (write! @forms) (write! tx))))))

;; ---------------------------------------------------------------------------
;; The files at a ref

(defn- files-at
  "`{path {:blob :reader}}` of the files stored for a ref."
  [db ref-name]
  (into {}
        (map (fn [[path blob reader]] [path {:blob blob :reader reader}]))
        (d/q '[:find ?path ?blob ?reader :in $ ?name
               :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
               [?file :code.file/path ?path] [?file :code.file/blob ?blob]
               [(get-else $ ?file :code.file/reader "clojure/1") ?reader]]
             db ref-name)))

(defn- file-id [ref-name path] (str ref-name ":" path))

(defn- replace-file
  "Transaction data that makes what is stored for a file `{:ns :error :hashes}`."
  [db ref-name reader path oid {:keys [ns error hashes]}]
  (let [id (file-id ref-name path)
        old (when (d/entity db [:code.file/id id])
              (d/pull db [:db/id :code.file/ns :code.file/error
                          {[:code.file/forms :limit nil] [:db/id :code.form/hash]}]
                      [:code.file/id id]))
        old-hashes (into #{} (map :code.form/hash) (:code.file/forms old))]
    (concat
     (for [{:keys [:db/id :code.form/hash]} (:code.file/forms old)
           :when (not (hashes hash))]
       [:db/retract (:db/id old) :code.file/forms id])
     (for [[attribute value] {:code.file/ns ns :code.file/error error}
           :when (and (nil? value) (get old attribute))]
       [:db/retract (:db/id old) attribute (get old attribute)])
     [(let [new (form-refs (remove old-hashes hashes))]
        (cond-> {:code.file/id id
                 :code.file/ref [:code.ref/name ref-name]
                 :code.file/path path
                 :code.file/blob oid
                 :code.file/reader (tag reader)}
          (seq new) (assoc :code.file/forms new)
          ns (assoc :code.file/ns ns)
          error (assoc :code.file/error error)))])))

(defn- ref-readers [db ref-name]
  (set (:code.ref/readers (d/entity db [:code.ref/name ref-name]))))

(defn- move-ref
  "Transaction data that sets the commit, a lookup ref, that a ref is indexed at.
  Files of readers that are not used now are no longer those of the commit."
  [db ref-name commit readers]
  (concat (for [reader (ref-readers db ref-name) :when (not ((tags readers) reader))]
            [:db/retract [:code.ref/name ref-name] :code.ref/readers reader])
          [{:code.ref/name ref-name :code.ref/commit commit :code.ref/readers (vec (tags readers))}]))

(defn- index-files!
  "Make the files stored for `ref-name` those of the commit `tip`, at once."
  [conn object-store readers ref-name tip]
  (let [db @conn
        stored (files-at db ref-name)
        current (into {} (map (fn [[path [_ oid]]] [path oid]))
                      (changed-files object-store #(or (reader-for readers %) (stored %)) nil
                                     (:tree (reachable/commit object-store tip))))
        forms (volatile! [])
        read! (file-reader object-store readers #(vswap! forms conj %))
        tx (into (vec (for [[path {:keys [blob]}] stored
                            ;; A file without its reader stays while it is true.
                            :when (if (reader-for readers path)
                                    (not (current path))
                                    (not= blob (current path)))]
                        [:db/retractEntity [:code.file/id (file-id ref-name path)]]))
                 (mapcat (fn [[path oid]]
                           (let [reader (reader-for readers path)]
                             (when (and reader (not= {:blob oid :reader (tag reader)} (stored path)))
                               (replace-file db ref-name reader path oid (read! path oid))))))
                 current)]
    (d/transact conn (conj @forms {:code.ref/name ref-name}))
    (d/transact conn (into tx (move-ref db ref-name [:geschichte.commit/git-oid tip] readers)))))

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

(defn install!
  "Add the attributes of the index to a repository that lacks them."
  [conn]
  (when-not (contains? (d/schema @conn) :code.commit/readers)
    (d/transact conn schema))
  nil)

(defn- index-ref! [conn {:keys [ref object-store] :as opts}]
  (let [ref (or ref (repo/current-ref conn))
        readers (options->readers opts)]
    (install! conn)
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
                                       (map #(vector :db/retractEntity [:code.file/id (file-id ref %)]))
                                       (keys (files-at db ref)))))
              {:ref ref :commit nil :commits 0 :unreadable {}})
            (let [commits (commits-to-index @conn object-store readers tip)]
              ;; The newest first: they record their ancestors with them.
              (doseq [{:keys [oid]} (rseq commits)]
                (checkout/record-history! conn oid {:object-store object-store
                                                    :history-materialization-limit
                                                    Long/MAX_VALUE}))
              (index-history! conn object-store readers commits)
              (when-not (and (= tip (indexed-commit @conn ref))
                             (every? (ref-readers @conn ref) (tags readers)))
                (index-files! conn object-store readers ref tip))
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
    :readers       what reads the files, all of them: `[clojure]` by default. One
                   that was not used before reads its files in all of history.
    :object-store  an open `geschichte.git.store` to read with"
  ([conn] (index! conn nil))
  ([conn opts] (locking conn (index-ref! conn opts))))

(defn commit-tx
  "Transaction data that adds one new commit to the index, for the transaction
  that creates the commit, after the data that does:

    (let [plan (repo/prepare-commit conn {:message … :author …})
          index (code/commit-tx @conn plan {\"budget.xlsx\" bytes, \"old.clj\" nil} opts)]
      (d/transact conn [[:db.fn/call (fn [db] (into (repo/prepared-commit-tx db plan) index))]]))

  `files` has the new bytes of each path the commit changes, nil when it is
  deleted. Writes nothing, and reads only `files`, so it takes no longer than
  they do. Returns nil if `plan` commits nothing or the index is not at the
  parent of the commit: `index!` then catches up afterwards. The repository
  must have the attributes of the index (`install!`). Takes `:readers`, as
  `index!` does."
  ([db plan files] (commit-tx db plan files nil))
  ([db {:keys [ref head commit]} files opts]
   (let [readers (options->readers opts)
         wanted (tags readers)
         indexed (get-in (d/entity db [:code.ref/name ref]) [:code.ref/commit])]
     (when (and commit
                (= head (:geschichte.commit/id indexed))
                (or (nil? head)
                    (and (every? (ref-readers db ref) wanted)
                         (every? (commit-readers db (:db/id indexed)) wanted))))
       (let [lookup [:geschichte.commit/id (:geschichte.commit/id commit)]
             files (for [[path payload] (sort-by key files)
                         :let [reader (reader-for readers path)] :when reader
                         :let [{:keys [forms] :as file} (when payload (read-file reader path payload))
                               entities (mapv form-entity forms)
                               id [:code.file/id (file-id ref path)]
                               old (when (d/entity db id)
                                     (d/pull db [{[:code.file/forms :limit nil] [:code.form/hash]}] id))]]
                     {:path path :reader reader :payload payload :stored (when old id)
                      :entities entities
                      :file (assoc (select-keys file [:ns :error])
                                   :hashes (into #{} (map :code.form/hash) entities))
                      :before (into #{} (map :code.form/hash) (:code.file/forms old))})]
         (vec
          (concat
           (vals (into {} (for [{:keys [entities before]} files
                                {:code.form/keys [hash] :as entity} entities
                                ;; Those the file had are stored.
                                :when (not (before hash))]
                            [hash entity])))
           [{:code.ref/name ref}]
           (mapcat (fn [{:keys [path reader payload file stored before]}]
                     (let [added (set/difference (:hashes file) before)
                           removed (set/difference before (:hashes file))]
                       (concat
                        (when (or (seq added) (seq removed))
                          [(change-entity (str (second lookup) ":" path) lookup [path added removed])])
                        (cond payload (replace-file db ref reader path (object/object-id :blob payload) file)
                              stored [[:db/retractEntity stored]]))))
                   files)
           [(assoc (apply hash-map lookup) :code.commit/readers (vec wanted))]
           (move-ref db ref lookup readers))))))))

;; ---------------------------------------------------------------------------
;; Two versions of a file

(defn- unpaired
  "The forms of `forms` without one like it in `others`, each used once."
  [forms others]
  (let [like (juxt :kind :name :defines :text)]
    (first (reduce (fn [[left available] form]
                     (if (pos? (get available (like form) 0))
                       [left (update available (like form) dec)]
                       [(conj left form) available]))
                   [[] (frequencies (map like others))] forms))))

(defn- affected
  "The forms that use what `changed` defines, directly or by another form."
  [forms changed touches?]
  (let [defined #(into #{} (mapcat :defines) %)]
    (loop [names (defined changed) seen names left forms found #{}]
      (let [uses? (fn [{:keys [uses]}]
                    (or (some names uses)
                        (when touches? (some #(touches? % names) uses))))
            users (if (seq names) (filterv uses? left) [])
            fresh (set/difference (defined users) seen)]
        (if (empty? users)
          (filterv found forms)
          (recur fresh (into seen fresh) (remove (set users) left) (into found users)))))))

(defn diff
  "What differs between the bytes `before` and `after` of the file `path`,
  either of them nil when there is no file. Needs no repository. A map with

    :changes   forms that were added, removed or edited, as `:kind`, `:name`,
               `:defines`, and the text `:before` and `:after`, nil for none.
               When rows were inserted or deleted, cells that only moved are no
               changes. `:name` is then that in the new version, `:was` that in
               the old one if it is another or the row is gone, and a formula
               `:before` is as the move alone would have left it
    :moves     the rows and columns that were inserted, by their numbers in the
               new version, or deleted, by those in the old one, such as
               `{:sheet \"Budget\" :inserted \"5:7\"}`. It is what explains the
               difference with the fewest changes
    :affected  forms of the new version that are the same but use what changed,
               such as formulas over an edited cell, as `:kind`, `:name`,
               `:defines` and `:text`
    :parts     names of other things in the file that differ, if its reader
               tells, such as the styles of a document
    :errors    why a version could not be read (in full): the rest is then not
               all there is

  Returns nil when none of the `:readers` (`[clojure]` by default) reads such
  files."
  ([path before after] (diff path before after nil))
  ([path before after opts]
   (when-let [reader (reader-for (options->readers opts) path)]
     (let [[old new] (map #(when % (read-file reader path %)) [before after])
           moves (when-let [moves (:moves reader)]
                   (when (and old new) (moves (:forms old) (:forms new))))
           old-forms (if moves (mapv ((:follow reader) moves) (:forms old)) (:forms old))
           ;; These are changes whatever is in their place now.
           lost? (some-fn :gone :broken)
           kept (remove lost? old-forms)
           removed (into (unpaired kept (:forms new)) (filter lost?) old-forms)
           added (unpaired (:forms new) kept)
           ;; The same thing in both versions is paired in order.
           numbered (fn [forms]
                      (second (reduce (fn [[seen rows] form]
                                        (let [id [(:name form) (:defines form) (:gone form)]
                                              ;; What has no name is not the same thing.
                                              id (if (seq (:defines form)) id [id (:kind form) (:text form)])]
                                          [(update seen id (fnil inc 0))
                                           (conj rows [[id (seen id 0)] form])]))
                                      [{} []] forms)))
           [old-rows new-rows] (map numbered [removed added])
           [old-by-id new-by-id] (map #(into {} %) [old-rows new-rows])
           shown (fn [form] (update (select-keys form [:kind :name :defines]) :defines (comp vec sort)))
           parts (for [part (distinct (mapcat (comp keys :parts) [old new]))
                       :when (not= (get-in old [:parts part]) (get-in new [:parts part]))] part)
           errors (cond-> {}
                    (:error old) (assoc :before (:error old))
                    (:error new) (assoc :after (:error new)))]
       (cond-> {:changes (into (mapv (fn [[id form]]
                                       (let [{:keys [text was]} (old-by-id id)]
                                         (cond-> (assoc (shown form) :before text :after (:text form))
                                           was (assoc :was was))))
                                     new-rows)
                               (for [[id form] old-rows :when (not (contains? new-by-id id))]
                                 (cond-> (assoc (shown form) :before (:text form) :after nil)
                                   (:was form) (assoc :was (:was form)))))
                :affected (let [touches? (:touches? reader)
                                unchanged (remove (set added) (:forms new))
                                ;; What is gone has a name of the old version, by
                                ;; which something else may go now.
                                gone (into #{} (comp (filter :gone) (mapcat :defines)) removed)
                                heirs (into #{} (comp (filter (fn [{:keys [uses]}]
                                                                (or (some gone uses)
                                                                    (when touches? (some #(touches? % gone) uses)))))
                                                      (mapcat :defines))
                                            (when (seq gone) kept))
                                direct (filter #(some heirs (:defines %)) unchanged)
                                changed (concat (remove :gone removed) added direct)
                                found (into (set direct) (affected unchanged changed touches?))]
                            (into [] (comp (filter found) (map #(assoc (shown %) :text (:text %)))) unchanged))}
         moves (assoc :moves moves)
         (seq parts) (assoc :parts (vec (sort parts)))
         (seq errors) (assoc :errors errors))))))

;; ---------------------------------------------------------------------------
;; Questions

(defn- locate
  "Add the `:line` of each Clojure form to `rows` with a `:path`, `:blob` and
  `:text`."
  [conn object-store rows]
  (store/with-store
    (or object-store conn)
    (fn [object-store]
      (into []
            (mapcat (fn [[[path blob] rows]]
                      (if (read/clojure-file? path)
                        (let [text (String. ^bytes (store/read-payload object-store blob) "UTF-8")
                              lines (reduce (fn [lines {:keys [text line]}]
                                              (update lines text #(or % line)))
                                            {} (read/slices text))]
                          (map #(-> % (assoc :line (lines (:text %))) (dissoc :blob)) rows))
                        (map #(dissoc % :blob) rows))))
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
