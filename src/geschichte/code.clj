(ns geschichte.code
  "The Clojure code in a repository as data: definitions, who uses them, and
  how they changed, next to the commits they came from.

  `index!` reads the files of a ref and of its history, and brings the index up
  to date when called again. Each top-level form is stored once, however many
  files and commits contain it. For each commit the index has the forms it
  added and removed; for each indexed ref, the forms its files have now.

  Names are resolved from the source (see `lesart.clojure`): nothing is
  loaded or evaluated, so code of others can be indexed. That a macro or a
  computed symbol refers to a var goes unnoticed.

  Other files than Clojure ones are indexed the same way when a reader for them
  is given: see `geschichte.code.lesart` for those of other languages and of
  documents, and `clojure` for what a reader is. `diff` compares two versions of a file and needs no index.

  Two optional namespaces build on this: `geschichte.code.embed` finds forms by
  meaning and `geschichte.code.ast` by structure."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.code.alias :as alias]
            [geschichte.code.generated :as generated]
            [lesart.clojure :as read]
            [geschichte.content :as content]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.object :as object]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.git.tree-changes :as tree-changes]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.schema :as repository-schema])
  (:import [java.math MathContext]
           [java.util HashMap HashSet LinkedHashMap]
           [java.util.concurrent Callable ExecutionException Executors ExecutorService Future ThreadFactory]))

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
     ;; What a list of forms shows, without the text: see `listing`.
     (attribute :code.form/listing :db.type/string)
     (attribute :code.form/kind :db.type/keyword)           ; :defn, :ns, :deftest
     (attribute :code.form/name :db.type/string indexed)    ; "merge-base"
     (attribute :code.form/ns :db.type/string indexed)
     ;; "namespace/name" of vars. An `ns` form defines "namespace" and uses
     ;; those it requires.
     (attribute :code.form/defines :db.type/string many indexed)
     (attribute :code.form/uses :db.type/string many indexed)
     (attribute :code.form/keywords :db.type/keyword many indexed) ; qualified only
     ;; What names stand for, "app.Task -> app.model.Task". `uses` follows them.
     (attribute :code.form/aliases :db.type/string many)

     ;; A file as it is at an indexed ref.
     (attribute :code.file/id :db.type/string identity)     ; "refs/heads/main:src/a.clj"
     (attribute :code.file/ref :db.type/ref)
     (attribute :code.file/path :db.type/string indexed)
     (attribute :code.file/blob :db.type/string)
     (attribute :code.file/ns :db.type/string indexed)
     (attribute :code.file/forms :db.type/ref many)
     ;; The line of each form, see `pack-lines`.
     (attribute :code.file/lines :db.type/string)
     (attribute :code.file/error :db.type/string)           ; why it could not be read
     (attribute :code.file/reader :db.type/string)          ; "office/1"
     ;; Of a file that is in no commit: another one if it may have changed.
     (attribute :code.file/stamp :db.type/string)
     (attribute :code.ref/name :db.type/string identity)
     (attribute :code.ref/commit :db.type/ref)
     ;; How its files are stored: 1 with the lines of all forms.
     (attribute :code.ref/layout :db.type/long)
     (attribute :code.ref/readers :db.type/string many)     ; whose files are those of the commit

     ;; What a commit did to a file. Forms a merge took over from one of its
     ;; parents are not changes.
     (attribute :code.change/id :db.type/string identity)   ; "<commit oid>:src/a.clj"
     (attribute :code.change/commit :db.type/ref)
     (attribute :code.change/path :db.type/string)
     (attribute :code.change/added :db.type/ref many)
     (attribute :code.change/removed :db.type/ref many)
     ;; What moved in a file whose names are positions, as EDN, and for a merge
     ;; the parent that this is about: the one the file was taken from, if any.
     (attribute :code.change/moves :db.type/string)
     (attribute :code.change/parent :db.type/ref)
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
  in a repository, like \"namespace/name\" or \"path#section\". `:aliases` tell
  what names stand for that other files may use, see `geschichte.code.alias`.

  A reader may have a function `:versions` of a path and the bytes of two versions
  of a file, for `changed`. It returns what `:read` does of each, but may leave out
  forms that are the same in both.

  For `diff`, a form may have a `:result`, what the file says that it evaluates
  to; it is no part of the form in the index. A reader may return `:parts`, a map from what else is in the file
  to a digest, and have a function `:touches?` of a used name and a set of
  defined ones, for names that stand for several, like a range of cells. When
  names are positions, like \"Sheet1!B5\", it may also have

    :moves   a function of the forms of an old and a new version, that returns
             data on what moved between them, nil for nothing
    :follow  a function of such data, that returns one of an old form: the form
             as it reads after that. When it has another name, `:was` is the one
             it had; it is `:gone` if it no longer is there, and `:broken` if
             something that it uses is not
    :undo    a function of such data, that returns that for the way back"
  {:name :clojure :version 3 :extensions read/extensions
   :read (fn [path ^bytes payload] (read/file path (String. payload "UTF-8")))
   :versions (fn [path ^bytes before ^bytes after]
               (read/versions path (String. before "UTF-8") (String. after "UTF-8")))})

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

(defn- most-bytes [{:keys [max-bytes]}] (or max-bytes default-max-bytes))

(defn max-bytes
  "How large a file at `path` may be so that one of the `:readers` reads it, nil if
  none reads such files."
  [path opts]
  (some-> (reader-for (options->readers opts) path) most-bytes))

(defn- too-large?
  "`payload` is `:too-large` if it was not even read."
  [reader payload]
  (or (= :too-large payload) (> (alength ^bytes payload) (long (most-bytes reader)))))

(defn- read-file [{:keys [read] :as reader} path payload]
  (if (too-large? reader payload)
    {:error "Too large"}
    (try (read path payload)
         (catch Exception e {:error (or (ex-message e) (str (class e)))})
         (catch StackOverflowError _ {:error "Nested too deeply"}))))

(defn- read-versions
  "`read-file` of two versions, either of them nil for none, maybe without forms
  that are the same in both."
  [{:keys [versions] :as reader} path before after]
  (or (when (and versions before after (not-any? #(too-large? reader %) [before after]))
        (try (versions path before after)
             (catch Exception _ nil)
             (catch StackOverflowError _ nil)))
      (mapv #(when % (read-file reader path %)) [before after])))

;; ---------------------------------------------------------------------------
;; Forms

(defn- first-line [text]
  (or (first (str/split-lines text)) ""))

(defn- listing
  "What the entity of a form tells but for its text, of which it has the first line,
  in one string. An index has the attributes of all entities next to each other,
  so that many forms can be shown without reading much else."
  [{:code.form/keys [hash kind name ns defines text]}]
  (str/join "\u001f" [(subs hash 0 8) (if kind (subs (str kind) 1) "") name ns
                      (str/join "\u001e" (sort defines)) (first-line text)]))

(defn- listed [listing]
  (let [[hash kind name ns defines summary] (str/split listing #"\u001f" 6)]
    {:hash hash :kind (when (seq kind) (keyword kind)) :name (not-empty name) :ns (not-empty ns)
     :defines (if (seq defines) (str/split defines #"\u001e") []) :summary summary}))

(defn- with-listing [entity]
  (assoc entity :code.form/listing (listing entity)))

(defn- form-entity [{:keys [text kind name ns defines uses keywords aliases]}]
  (let [aliases (sort (map alias/->text aliases))
        identity (pr-str (cond-> [ns text (sort defines) (sort uses) (sort keywords)]
                           (seq aliases) (conj aliases)))]
    (with-listing
      (cond-> {:code.form/hash (object/object-id :blob (object/utf8 identity))
               :code.form/text text}
        kind (assoc :code.form/kind kind)
        name (assoc :code.form/name name)
        ns (assoc :code.form/ns ns)
        (seq defines) (assoc :code.form/defines (vec defines))
        (seq uses) (assoc :code.form/uses (vec uses))
        (seq aliases) (assoc :code.form/aliases (vec aliases))
      ;; Datahike takes two keywords like [:user/id :user/name] for a lookup
      ;; ref when the first is a unique attribute, so pairs are made longer.
        (seq keywords) (assoc :code.form/keywords (cond-> (vec keywords)
                                                    (= 2 (count keywords))
                                                    (conj (first keywords))))))))

(defn- text-lines
  "The first line of each of `texts`, forms of a file, nil for one that is not in
  it as it is."
  [^String file texts]
  (let [breaks (int-array (keep-indexed (fn [i c] (when (= \newline c) i)) file))]
    (into {} (for [^String text texts
                 ;; A form may leave out parts, but begins as it does in the file.
                   :let [begin (first (str/split-lines text))
                         at (if (str/blank? begin) -1 (let [at (.indexOf file text)] (if (neg? at) (.indexOf file ^String begin) at)))]]
               [text (when-not (neg? at) (inc (areduce breaks i n 0 (if (< (aget breaks i) at) (inc n) n))))]))))

(defn- pack-lines
  "The lines of the forms of a file, `{hash line}`, as a short string that also
  says of which blob: \"8d0f41c2 a3f9:1 07be:12\". Of the hashes it has as much as
  tells those in the file apart, or it is nil if that is more than `listing` has."
  [blob lines]
  (let [size (when (seq lines)
               (first (filter (fn [size] (apply distinct? (map #(subs % 0 size) (keys lines)))) (range 4 9))))]
    (when (or size (empty? lines))
      (str/join " " (cons (subs blob 0 8)
                          (for [[hash line] (sort-by val lines)] (str (subs hash 0 size) ":" line)))))))

(defn- unpack-lines
  "A function of a hash that returns the line, nil if the form has none, or nil
  instead of it if the lines are not those of `blob`."
  [blob packed]
  (let [[of & entries] (some-> packed (str/split #" "))]
    (when (= of (subs blob 0 8))
      (let [size (str/index-of (or (first entries) ":") ":")
            lines (into {} (map (fn [entry] [(subs entry 0 size) (parse-long (subs entry (inc size)))])) entries)]
        (fn [hash] (lines (subs hash 0 size)))))))

(defn- lines-of-forms
  "`{hash line}` of the forms of a file, where it is text. Of a form that is there
  twice, the first line."
  [^bytes payload forms entities]
  (let [found (if (every? :line forms)
                (map :line forms)
                (let [file (String. payload "UTF-8")]
                  (when-not (str/includes? file "\u0000")   ; Like Office documents.
                    (map (text-lines file (map :text forms)) (map :text forms)))))]
    (into {} (for [[{:code.form/keys [hash]} line] (reverse (map vector entities found)) :when line]
               [hash line]))))

(def ^:private max-ahead-bytes
  "Of files that are read before their turn: they wait in memory."
  (* 16 1024 1024))

(defn- reading-threads
  "Reads what is asked for on all processors. The threads have as much stack as the
  main thread usually has, for code that is deeply nested."
  ^ExecutorService []
  (Executors/newFixedThreadPool
   (.availableProcessors (Runtime/getRuntime))
   (reify ThreadFactory
     (newThread [_ task]
       (doto (Thread. nil task "geschichte-index" (* 8 1024 1024)) (.setDaemon true))))))

(defn- on-threads
  "The results of `f` for all `items`, in order, computed on all processors."
  [f items]
  (if (next items)
    (let [threads (reading-threads)]
      (try
        (let [tasks (mapv (fn [item] (let [^Callable task #(f item)] (.submit threads task))) items)]
          (mapv (fn [^Future task]
                  (try (.get task) (catch ExecutionException e (throw (ex-cause e)))))
                tasks))
        (finally (.shutdownNow threads))))
    (mapv f items)))

(defn- file-reader
  "Functions of the files whose bytes `payload` returns by path and blob, or
  `:too-large`. `:ahead!`
  takes a lazy sequence of `[path blob]`, the files that `:read!` will be asked for,
  in about that order: `threads` read some of them before. Only the caller's thread
  calls `payload`.

  `:read!`, of a path and a blob, returns `{:ns :error :hashes :lines}`.
  `:new-forms!` returns the forms that it has read for the first time since it was
  called last. `:moves!`, of a path and two blobs, returns what moved between
  them."
  [payload-of readers ^ExecutorService threads]
  (let [new (volatile! [])
        known (HashMap.)
        seen (HashSet.)
        read-blob (fn [reader path oid] (read-file reader path (payload-of path oid)))
        read-all (fn [reader path payload]
                   (let [{:keys [forms] :as file} (read-file reader path payload)
                         entities (mapv form-entity forms)]
                     (assoc file :entities entities :lines (lines-of-forms payload forms entities))))
        ;; Clojure forms do not depend on the path. Others are named by it.
        id-of (fn [reader path oid] [oid (if (= :clojure (:name reader)) (read/extension path) path)])
        upcoming (volatile! nil)
        ;; What is read ahead: `[future size]` by id, the oldest first.
        ahead (LinkedHashMap.)
        ahead-bytes (volatile! 0)
        drop! (fn [id] (when-let [[_ size :as found] (.remove ahead id)] (vswap! ahead-bytes - size) found))
        read-ahead! (fn []
                      (loop []
                        (when (and (< (long @ahead-bytes) (long max-ahead-bytes)) (< (.size ahead) 256))
                          (when-let [[[path oid]] (seq @upcoming)]
                            (vswap! upcoming rest)
                            (let [reader (reader-for readers path) id (id-of reader path oid)]
                              (when-not (or (.containsKey known id) (.containsKey ahead id))
                                (let [payload (payload-of path oid)
                                      size (if (= :too-large payload) 0 (alength ^bytes payload))
                                      ^Callable task #(read-all reader path payload)]
                                  (.put ahead id [(.submit threads task) size])
                                  (vswap! ahead-bytes + size))))
                            (recur)))))
        ;; The version before is mostly the one read last.
        recent (volatile! ())
        remember! (fn [id forms] (vswap! recent #(take 3 (cons [id forms] %))) forms)
        forms! (fn [reader path oid]
                 (or (some (fn [[id forms]] (when (= id [oid path]) forms)) @recent)
                     (remember! [oid path] (:forms (read-blob reader path oid)))))]
    {:new-forms! (fn [] (let [forms @new] (vreset! new []) forms))
     :ahead!
     (fn [files]
       ;; What was not asked for would stay forever.
       (doseq [id (vec (.keySet ahead))] (drop! id))
       (vreset! upcoming files))
     :moves!
     (fn [path old new]
       (when-let [{:keys [moves] :as reader} (reader-for readers path)]
         (when (and moves old new)
           (moves (forms! reader path old) (forms! reader path new)))))
     :read!
     (fn [path oid]
       (let [reader (reader-for readers path)
             id (id-of reader path oid)]
         (or (.get known id)
             (let [_ (read-ahead!)
                   [^Future task] (drop! id)
                   {:keys [forms entities] :as file}
                   (if task
                     (try (.get task) (catch ExecutionException e (throw (ex-cause e))))
                     (read-all reader path (payload-of path oid)))
                   result (assoc (select-keys file [:ns :error :lines])
                                 :hashes (into #{} (map :code.form/hash) entities))]
               (doseq [{:code.form/keys [hash] :as entity} entities]
                 (when (.add seen hash) (vswap! new conj entity)))
               (.put known id result)
               (when (:moves reader) (remember! [oid path] forms))
               result))))}))

(defn- last-eid
  "The highest entity id that `db` can hold. Datahike 0.9 counts entities in a
  partition of its own."
  ^long [db]
  (long (or (:max-eid db) (+ 17592186044416 (long (:max-t db))))))

(defn- scan
  "What `xform` makes of all datoms of `attribute`, in order of their entities.
  It gets those of one entity together, but not all entities, as all processors
  take part: most of the time goes into loading the index."
  [db attribute xform]
  ;; `in`: the attribute as datoms hold it, which is its id in Datahike 0.9.
  (when-let [{:keys [e] in :a} (first (d/datoms db :aevt attribute))]
    (let [end (inc (last-eid db))
          size (max 1000 (quot (- end (long e)) (* 4 (.availableProcessors (Runtime/getRuntime)))))]
      (into [] cat
            (on-threads (fn [from]
                          (into [] (comp (take-while (fn [{:keys [a e]}] (and (= a in) (< (long e) (+ (long from) size)))))
                                         xform)
                                (d/seek-datoms db :aevt attribute from)))
                        (range e end size))))))

(defn- listings
  "`{form listed}` of `forms`, a set."
  [db forms]
  (let [read-one (fn [form]
                   [form (listed (or (:v (first (d/datoms db :aevt :code.form/listing form)))
                                     ;; Written by a version that did not store it.
                                     (listing (d/pull db [:code.form/hash :code.form/text :code.form/kind :code.form/name
                                                          :code.form/ns [:code.form/defines :limit nil]] form))))])
        ;; What is next to each other in the index is read faster together.
        found (if (< 20 (count forms))
                (into {} (scan db :code.form/listing (comp (filter (comp forms :e)) (map (juxt :e (comp listed :v))))))
                {})]
    (into found (comp (remove found) (map read-one)) forms)))

(defn- stored-form
  "An entity that was pulled, as its reader returned it, but for what it uses."
  [{:code.form/keys [text kind name defines]}]
  {:text text :kind kind :name name :defines (set defines)})

(defn- form-refs [hashes]
  (mapv (fn [hash] [:code.form/hash hash]) hashes))

;; ---------------------------------------------------------------------------
;; Trees

(defn changed-files
  "`{path [old-blob new-blob]}` of the files that differ between two trees and
  whose path is `wanted?`. Either tree may be nil."
  [object-store wanted? old new]
  (let [blob (fn [{:keys [mode oid]}]
               ;; Links and submodules have no code in them.
               (when-not (#{"120000" "160000"} mode) oid))]
    (into {}
          (keep (fn [[path [old new]]]
                  (let [old (blob old) new (blob new)]
                    ;; Else only the mode differs.
                    (when (not= old new) [path [old new]]))))
          (tree-changes/changes object-store old new {:file? wanted?}))))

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

(defn- parent-changes
  "The `changed-files` between each parent of a commit and the commit itself."
  [object-store wanted? {:keys [tree parents]}]
  (mapv #(changed-files object-store wanted? (when % (:tree (reachable/commit object-store %))) tree)
        (or (seq parents) [nil])))

(defn- files-to-read
  "The files that `commit-changes` reads for these changes, `[path blob]`, in about
  that order. Those that a merge took from one side were read before."
  [[change & others]]
  (for [[path [old new]] (sort-by key change)
        :when (every? #(contains? % path) others)
        oid [new old] :when oid]
    [path oid]))

(defn- commit-changes
  "What `commit` did, by the `changes` from its parents, as
  `[path added removed more]` with form hashes. `more` has what `moved?` paths
  need for their history: the `:moves`, and the `:parent` of a merge."
  [moved? {:keys [read! moves!]} {:keys [parents]} changes]
  (let [[change & others] changes
        hashes (fn [path oid] (if oid (:hashes (read! path oid)) #{}))
        merge? (seq others)]
    (for [path (sort (into (set (keys change)) (when merge? (filter moved? (mapcat keys others)))))
          ;; A file that is the same in any parent was taken over from it.
          :let [[old new] (change path)
                from (when merge? (some (fn [[parent change]] (when-not (contains? change path) parent)) (map vector parents changes)))]
          :when (or (not from) (moved? path))
          :let [now (hashes path new)
                before (cons (hashes path old)
                             ;; History of places goes on with one parent, so it
                             ;; needs all that differs from that one.
                             (when-not (moved? path)
                               (map #(hashes path (first (get % path))) others)))
                added (when-not from (reduce #(reduce disj %1 %2) now before))
                removed (when-not from (reduce disj (reduce #(into #{} (filter %2) %1) before) now))
                moves (when-not from (moves! path old new))
                parent (when (and merge? (moved? path)) (or from (first parents)))]
          :when (or (seq added) (seq removed) parent)]
      [path added removed (cond-> nil moves (assoc :moves moves) parent (assoc :parent parent))])))

(defn- change-entity [id commit [path added removed {:keys [moves parent]}]]
  (cond-> {:code.change/id id :code.change/commit commit :code.change/path path}
    (seq added) (assoc :code.change/added (form-refs added))
    (seq removed) (assoc :code.change/removed (form-refs removed))
    moves (assoc :code.change/moves (pr-str moves))
    parent (assoc :code.change/parent [:geschichte.commit/git-oid parent])))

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

(defn- one-by-one
  "A sequence that is realized one item at a time, not in chunks."
  [items]
  (lazy-seq (when-let [[item & more] (seq items)] (cons item (one-by-one more)))))

(defn- index-history! [conn object-store readers {:keys [new-forms! ahead!] :as reading} commits]
  (let [db @conn
        ;; Lazy, for the files to be read ahead of the commit that is written.
        plans (map (fn [{:keys [oid] :as commit}]
                     (let [entity (:e (first (d/datoms db :avet :geschichte.commit/git-oid oid)))
                           done (commit-readers db entity)
                           readers (into {} (remove (comp done tag val)) readers)]
                       {:commit commit :entity entity :readers readers
                        :changes (parent-changes object-store #(reader-for readers %) commit)}))
                   (one-by-one commits))
        write! (fn [tx] (when (seq tx) (d/transact conn tx)))
        size #(+ 1 (count (:code.change/added %)) (count (:code.change/removed %)))]
    (ahead! (mapcat (comp files-to-read :changes) plans))
    (loop [plans plans forms [] tx [] pending 0]
      (if-let [{:keys [entity readers changes] {:keys [oid] :as commit} :commit} (first plans)]
        (let [changes (mapv (fn [[path :as change]]
                              (change-entity (str oid ":" path) [:geschichte.commit/git-oid oid] change))
                            (commit-changes #(:moves (reader-for readers %)) reading commit changes))
              tx (-> tx
                     (into (outdated-changes db readers entity))
                     (into changes)
                     (conj {:geschichte.commit/git-oid oid :code.commit/readers (vec (tags readers))}))
              forms (into forms (new-forms!))
              pending (+ pending 1 (reduce + (map size changes)))]
          (if (> (+ pending (* 10 (count forms))) 20000)
            ;; Forms come first, for the changes to refer to them.
            (do (write! forms) (write! tx) (recur (rest plans) [] [] 0))
            (recur (rest plans) forms tx pending)))
        (do (write! forms) (write! tx))))))

;; ---------------------------------------------------------------------------
;; The files at a ref

(defn- files-at
  "`{path {:blob :reader :stamp}}` of the files stored for a ref."
  [db ref-name]
  (into {}
        (map (fn [[path blob reader stamp]] [path {:blob blob :reader reader :stamp (not-empty stamp)}]))
        (d/q '[:find ?path ?blob ?reader ?stamp :in $ ?name
               :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
               [?file :code.file/path ?path] [?file :code.file/blob ?blob]
               [(get-else $ ?file :code.file/reader "clojure/1") ?reader]
               [(get-else $ ?file :code.file/stamp "") ?stamp]]
             db ref-name)))

(defn- file-id [ref-name path] (str ref-name ":" path))

(defn- replace-file
  "Transaction data that makes what is stored for a file `{:ns :error :hashes
  :lines :stamp}`, the last two if they are there. `refs` returns what refers to
  the forms with some hashes."
  [db ref-name refs reader path oid {:keys [ns error hashes lines stamp]}]
  (let [id (file-id ref-name path)
        packed (when lines (pack-lines oid lines))
        old (when (d/entity db [:code.file/id id])
              (d/pull db [:db/id :code.file/ns :code.file/error :code.file/stamp
                          {[:code.file/forms :limit nil] [:db/id :code.form/hash]}]
                      [:code.file/id id]))
        old-hashes (into #{} (map :code.form/hash) (:code.file/forms old))]
    (concat
     (for [{:keys [:db/id :code.form/hash]} (:code.file/forms old)
           :when (not (hashes hash))]
       [:db/retract (:db/id old) :code.file/forms id])
     (for [[attribute value] {:code.file/ns ns :code.file/error error :code.file/stamp stamp}
           :when (and (nil? value) (get old attribute))]
       [:db/retract (:db/id old) attribute (get old attribute)])
     [(let [new (refs (remove old-hashes hashes))]
        (cond-> {:code.file/id id
                 :code.file/ref [:code.ref/name ref-name]
                 :code.file/path path
                 :code.file/blob oid
                 :code.file/reader (tag reader)}
          (seq new) (assoc :code.file/forms new)
          packed (assoc :code.file/lines packed)
          ns (assoc :code.file/ns ns)
          stamp (assoc :code.file/stamp stamp)
          error (assoc :code.file/error error)))])))

(defn- ref-readers [db ref-name]
  (set (:code.ref/readers (d/entity db [:code.ref/name ref-name]))))

(def ^:private layout 1)

(defn- laid-out?
  "Whether the files at a ref, if there are any, are stored as they are now."
  [db ref-name]
  (let [{stored :code.ref/layout :as ref} (d/entity db [:code.ref/name ref-name])]
    (or (nil? ref) (= layout stored))))

(defn- move-ref
  "Transaction data that sets the commit, a lookup ref or nil, that a ref is indexed
  at. Files of readers that are not used now are no longer those of the commit."
  [db ref-name commit readers laid-out?]
  (concat (for [reader (ref-readers db ref-name) :when (not ((tags readers) reader))]
            [:db/retract [:code.ref/name ref-name] :code.ref/readers reader])
          [(cond-> {:code.ref/name ref-name :code.ref/readers (vec (tags readers))}
             commit (assoc :code.ref/commit commit)
             laid-out? (assoc :code.ref/layout layout))]))

(defn- store-files!
  "Make the files stored for `ref-name` those of `current`, `{path {:blob :stamp}}`,
  at once. `commit` is the lookup ref of the one they are of, if any."
  [conn readers {:keys [read! new-forms! ahead!]} ref-name current commit]
  (let [db @conn
        stored (files-at db ref-name)
        current? (laid-out? db ref-name)
        gone (for [[path {:keys [blob]}] stored
                   ;; A file without its reader stays while it is true.
                   :when (if (reader-for readers path)
                           (not (current path))
                           (not= blob (:blob (current path))))]
               path)
        to-read (for [[path {:keys [blob]}] current
                      :let [reader (reader-for readers path)]
                      :when (and reader (or (not current?)
                                            (not= {:blob blob :reader (tag reader)} (dissoc (stored path) :stamp))))]
                  [path blob])
        restamped (for [[path {:keys [blob stamp]}] current
                        :let [old (stored path)]
                        :when (and stamp (= blob (:blob old)) (not= stamp (:stamp old)))]
                    [:db/add [:code.file/id (file-id ref-name path)] :code.file/stamp stamp])]
    ;; A few stamps are not worth a transaction, which would only save that these
    ;; files are read once more.
    (when (or commit (seq gone) (seq to-read) (< 16 (count restamped)) (not current?)
              (not-every? (ref-readers db ref-name) (tags readers)))
      (ahead! to-read)
      (let [read (mapv (fn [[path oid]] [path oid (read! path oid)]) to-read)
            forms (into [] (remove (fn [{:code.form/keys [hash]}] (seq (d/datoms db :avet :code.form/hash hash)))) (new-forms!))
            new? (into #{} (map :code.form/hash) forms)
            refs (partial mapv (fn [hash] (if (new? hash) hash [:code.form/hash hash])))
            at {:db/id "the ref" :code.ref/name ref-name}]
        (d/transact conn (-> (into [at] (map (fn [{:code.form/keys [hash] :as form}] (assoc form :db/id hash))) forms)
                             (into (map (fn [path] [:db/retractEntity [:code.file/id (file-id ref-name path)]])) gone)
                             (into restamped)
                             (into (comp (mapcat (fn [[path oid file]]
                                                   (replace-file db ref-name refs (reader-for readers path) path oid
                                                                 (assoc file :stamp (:stamp (current path))))))
                                         (map #(cond-> % (:code.file/ref %) (assoc :code.file/ref "the ref"))))
                                   read)
                             (into (move-ref db ref-name commit readers true))))))
    {:read (count to-read) :gone (count gone)}))

(defn- index-tree!
  "Make the files stored for `ref-name` those of the commit `tip`."
  [conn object-store readers reading ref-name tip]
  (let [stored (files-at @conn ref-name)]
    (store-files! conn readers reading ref-name
                  (into {} (map (fn [[path [_ oid]]] [path {:blob oid}]))
                        (changed-files object-store #(or (reader-for readers %) (stored %)) nil
                                       (:tree (reachable/commit object-store tip))))
                  [:geschichte.commit/git-oid tip])))

(defn indexed-commit
  "The OID of the commit whose files are stored for `ref-name`."
  [db ref-name]
  (get-in (d/entity db [:code.ref/name ref-name]) [:code.ref/commit :geschichte.commit/git-oid]))

(defn- indexed-commit-id
  "The Geschichte id of the commit whose files are stored for `ref-name`."
  [db ref-name]
  (get-in (d/entity db [:code.ref/name ref-name]) [:code.ref/commit :geschichte.commit/id]))

(defn unreadable
  "`{path reason}` of the files at `ref-name` that could not be read in full."
  [db ref-name]
  (into {} (for [{file :e error :v} (d/datoms db :aevt :code.file/error)
                 :let [{:code.file/keys [path ref]} (d/entity db file)]
                 :when (= ref-name (:code.ref/name ref))]
             [path error])))

(defn current?
  "Whether the index has the latest commit of a branch, and `index!` with the same
  options nothing to do. Reads no files, and of `:readers` only the names and
  versions matter."
  ([conn] (current? conn nil))
  ([conn {:keys [ref] :as opts}]
   (let [db @conn
         ref (or ref (query/current-ref db))
         wanted (tags (options->readers opts))
         {:code.ref/keys [commit readers]} (when (:code.ref/layout (repository-schema/installed db)) (d/entity db [:code.ref/name ref]))]
     (boolean (and commit
                   (:geschichte.commit/git-oid commit)
                   (= (:geschichte.commit/id commit)
                      (get-in (d/entity db [:geschichte.ref/name ref]) [:geschichte.ref/target :geschichte.commit/id]))
                   (laid-out? db ref)
                   (every? (set readers) wanted)
                   (every? (commit-readers db (:db/id commit)) wanted))))))

(defn- add-listings!
  "Adds what `listing` returns to forms that were stored without it."
  [conn]
  (let [db @conn]
    (when-let [{:keys [e]} (first (d/datoms db :aevt :code.form/text))]
      ;; The first form gets its own last, so that it tells whether all have one.
      (when (empty? (d/datoms db :aevt :code.form/listing e))
        (let [done (into #{} (map :e) (d/datoms db :aevt :code.form/listing))]
          (doseq [forms (partition-all 5000 (rseq (into [] (comp (map :e) (remove done)) (d/datoms db :aevt :code.form/text))))]
            (d/transact conn (into [] cat
                                   (on-threads
                                    (fn [forms]
                                      (mapv (fn [form] [:db/add (:db/id form) :code.form/listing (listing form)])
                                            (d/pull-many db [:db/id :code.form/hash :code.form/text :code.form/kind :code.form/name
                                                             :code.form/ns [:code.form/defines :limit nil]] forms)))
                                    (partition-all 250 forms))))))))))

(defn install!
  "Add the attributes of the index to a repository that lacks them."
  [conn]
  (when-not (every? (repository-schema/installed @conn) (map :db/ident schema))
    (d/transact conn schema))
  (add-listings! conn)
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
            (let [commits (commits-to-index @conn object-store readers tip)
                  threads (reading-threads)
                  reading (file-reader (fn [path oid]
                                         (store/read-payload-within object-store oid (most-bytes (reader-for readers path))))
                                       readers threads)]
              (try
                ;; The newest first: they record their ancestors with them.
                (doseq [{:keys [oid]} (rseq commits)]
                  (checkout/record-history! conn oid {:object-store object-store
                                                      :history-materialization-limit
                                                      Long/MAX_VALUE}))
                (index-history! conn object-store readers reading commits)
                (when-not (and (= tip (indexed-commit @conn ref))
                               (laid-out? @conn ref)
                               (every? (ref-readers @conn ref) (tags readers)))
                  (index-tree! conn object-store readers reading ref tip))
                {:ref ref :commit tip :commits (count commits)
                 :unreadable (unreadable @conn ref)}
                (finally (.shutdownNow threads))))))))))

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
  ([conn opts]
   (locking conn
     (if (current? conn opts)
       (let [db @conn ref (or (:ref opts) (query/current-ref db))]
         {:ref ref :commit (indexed-commit db ref) :commits 0 :unreadable (unreadable db ref)})
       (index-ref! conn opts)))))

(defn indexed-files
  "`{path blob}` of the files that are indexed at a ref."
  [db ref-name]
  (update-vals (files-at db ref-name) :blob))

(defn index-files!
  "Index files that are not (yet) in a commit, such as those in a directory with
  what was edited in it, or bring that index up to date: only files with another
  stamp are read. Answers are then those for `:ref`, a name that no branch has. A
  map with

    :ref      a name for these files, \"worktree\" for instance
    :files    `{path stamp}` of all of them, also those that no reader reads. A
              stamp is a string that differs when the file does, or nil if that
              can't be told: the file is then read each time
    :read     a function of a path that returns the bytes of the file, nil if it
              is gone
    :readers  as in `index!`. With `:set-up`, a function that is called if there
              is something to read, these only have to have the right names and
              versions, and it returns those to read with
    :object-format  of the Git repository that these files are from, `:sha1` if it
              is not given

  Returns the `:ref`, how many files were `:read` or are `:gone`, and those that are
  `:unreadable`, as `index!` does. `definitions`, `uses`, `impact` and `unused` take
  the `:ref` and `:read` as options. History is about commits: see `index!`."
  [conn {:keys [ref files read set-up object-format] :as opts}]
  (locking conn
    (install! conn)
    (let [readers (options->readers opts)
          stored (files-at @conn ref)
          same? (fn [path stamp]
                  (let [{old :stamp :keys [reader]} (stored path)]
                    (and stamp (= old stamp) (= reader (tag (reader-for readers path))))))
          {same true others false} (group-by (fn [[path stamp]] (boolean (same? path stamp)))
                                             (filter #(reader-for readers (key %)) files))
          ;; Those that are few are not read twice.
          few? (<= (count others) 64)
          others (into [] cat
                       (on-threads (fn [files]
                                     (vec (for [[path stamp] files
                                                :let [payload (read path)] :when payload]
                                            [path {:blob (object/object-id (or object-format :sha1) :blob payload) :stamp stamp
                                                   :payload (when few? payload)}])))
                                   (partition-all 32 others)))
          payloads (into {} (map (fn [[path {:keys [payload]}]] [path payload])) others)
          current (-> (into {} (map (fn [[path stamp]] [path {:blob (:blob (stored path)) :stamp stamp}])) same)
                      (into (map (fn [[path file]] [path (dissoc file :payload)])) others))
          changed? (some (fn [[path {:keys [blob]}]]
                           (not= {:blob blob :reader (tag (reader-for readers path))} (dissoc (stored path) :stamp)))
                         current)
          readers (if (and set-up changed?) (options->readers {:readers (set-up)}) readers)
          threads (reading-threads)]
      (try
        (assoc (store-files! conn readers
                             (file-reader (fn [path _]
                                            ;; What changed meanwhile has another stamp next time.
                                            (or (payloads path) (read path) (byte-array 0)))
                                          readers threads)
                             ref current nil)
               :ref ref :unreadable (unreadable @conn ref))
        (finally (.shutdownNow threads))))))

(defn commit-tx
  "Transaction data that adds one new commit to the index, for the transaction
  that creates the commit, after the data that does:

    (let [plan (repo/prepare-commit conn {:message … :author …})
          index (code/commit-tx @conn plan {\"budget.xlsx\" bytes, \"old.clj\" nil} opts)]
      (d/transact conn [[:db.fn/call (fn [db] (into (repo/prepared-commit-tx db plan) index))]]))

  `files` has the new bytes of each path the commit changes, nil when it is
  deleted. Writes nothing, and reads only `files`, so it takes no longer than
  they do. Returns nil if `plan` commits nothing or a merge, or the index is not
  at the parent of the commit: `index!` then catches up afterwards. The repository
  must have the attributes of the index (`install!`). Takes `:readers`, as
  `index!` does."
  ([db plan files] (commit-tx db plan files nil))
  ([db {:keys [ref head commit]} files opts]
   (let [readers (options->readers opts)
         wanted (tags readers)
         indexed (get-in (d/entity db [:code.ref/name ref]) [:code.ref/commit])]
     (when (and commit
                (<= (count (:geschichte.commit/parents commit)) 1)
                (= head (:geschichte.commit/id indexed))
                (or (nil? head)
                    (and (every? (ref-readers db ref) wanted)
                         (every? (commit-readers db (:db/id indexed)) wanted))))
       (let [lookup [:geschichte.commit/id (:geschichte.commit/id commit)]
             laid-out? (laid-out? db ref)
             files (for [[path payload] (sort-by key files)
                         :let [reader (reader-for readers path)] :when reader
                         :let [{:keys [forms] :as file} (when payload (read-file reader path payload))
                               entities (mapv form-entity forms)
                               id [:code.file/id (file-id ref path)]
                               old (when (d/entity db id)
                                     (d/pull db [{[:code.file/forms :limit nil]
                                                  (cond-> [:code.form/hash]
                                                    (:moves reader) (into [:code.form/text :code.form/kind :code.form/name
                                                                           [:code.form/defines :limit nil]]))}] id))]]
                     {:path path :reader reader :payload payload :stored (when old id)
                      :entities entities
                      :file (cond-> (assoc (select-keys file [:ns :error])
                                           :hashes (into #{} (map :code.form/hash) entities))
                              ;; Else `index!` adds those of all files.
                              (and payload laid-out?) (assoc :lines (lines-of-forms payload forms entities)))
                      :before (into #{} (map :code.form/hash) (:code.file/forms old))
                      :moves (when (and old payload (:moves reader))
                               ((:moves reader) (map stored-form (:code.file/forms old)) forms))})]
         (vec
          (concat
           (vals (into {} (for [{:keys [entities before]} files
                                {:code.form/keys [hash] :as entity} entities
                                ;; Those the file had are stored.
                                :when (not (before hash))]
                            [hash entity])))
           [{:code.ref/name ref}]
           (mapcat (fn [{:keys [path reader payload file stored before moves]}]
                     (let [added (set/difference (:hashes file) before)
                           removed (set/difference before (:hashes file))]
                       (concat
                        (when (or (seq added) (seq removed))
                          [(change-entity (str (second lookup) ":" path) lookup [path added removed {:moves moves}])])
                        (cond payload (replace-file db ref form-refs reader path (object/object-id :blob payload) file)
                              stored [[:db/retractEntity stored]]))))
                   files)
           [(assoc (apply hash-map lookup) :code.commit/readers (vec wanted))]
           (move-ref db ref lookup readers laid-out?))))))))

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

(defn- affected-in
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

(defn- same-result?
  "Whether two results are the same up to the last digits of a number, in which
  programs differ."
  [a b]
  (or (= a b)
      (let [number (fn [text]
                     (when (and text (re-matches #"-?[0-9.]{1,40}([eE][+-]?[0-9]{1,3})?" text))
                       (try (.round (BigDecimal. ^String text) (MathContext. 14))
                            (catch NumberFormatException _ nil))))
            [a b] (map number [a b])]
        (boolean (and a b (zero? (.compareTo ^BigDecimal a ^BigDecimal b)))))))

(defn- shown
  "What tells which form of a file a form is."
  [form]
  (update (select-keys form [:kind :name :defines]) :defines (comp vec sort)))

(defn- changed-results
  "The forms of the new version whose result differs, with both results."
  [old-forms new-forms]
  (let [before (into {} (comp (remove :gone) (filter :result) (map (juxt :defines identity))) old-forms)]
    (vec (for [{:keys [defines result] :as form} new-forms
               :let [old (before defines)]
               :when (and (or result (and old (= (:kind old) (:kind form))))
                          (not (same-result? (:result old) result)))]
           (cond-> (assoc (shown form) :before (:result old) :after result)
             (:was old) (assoc :was (:was old)))))))

(defn- compare-versions
  "Which forms of the `old` version of a file were `:removed` and which of the
  `new` one `:added`, and these as the `:changes` of `diff`. The versions are as
  `read-file` returns them, nil when there is none. The changes have the `:line` in
  the new version if the reader tells."
  [reader old new]
  (let [moves (when-let [moves (:moves reader)]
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
        [old-by-id new-by-id] (map #(into {} %) [old-rows new-rows])]
    {:moves moves :old-forms old-forms :kept kept :removed removed :added added
     :changes (into (mapv (fn [[id form]]
                            (let [{:keys [text was]} (old-by-id id)]
                              (cond-> (assoc (shown form) :before text :after (:text form))
                                (:line form) (assoc :line (:line form))
                                was (assoc :was was))))
                          new-rows)
                    (for [[id form] old-rows :when (not (contains? new-by-id id))]
                      (cond-> (assoc (shown form) :before (:text form) :after nil)
                        (:was form) (assoc :was (:was form)))))}))

(defn diff
  "What differs between the bytes `before` and `after` of the file `path`,
  either of them nil when there is no file, or `:too-large` when it has more than
  `max-bytes` and was not read. Needs no repository. A map with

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
    :results   formulas of the new version with another result than before, with
               the one `:before` and `:after`, nil for none. These are results
               that the program that saved a file has stored in it: nothing is
               computed here, and some programs store none or leave old ones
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
           {:keys [moves old-forms kept removed added changes]} (compare-versions reader old new)
           parts (for [part (distinct (mapcat (comp keys :parts) [old new]))
                       :when (not= (get-in old [:parts part]) (get-in new [:parts part]))] part)
           results (changed-results old-forms (:forms new))
           errors (cond-> {}
                    (:error old) (assoc :before (:error old))
                    (:error new) (assoc :after (:error new)))]
       (cond-> {:changes (mapv #(dissoc % :line) changes)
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
                                found (into (set direct) (affected-in unchanged changed touches?))]
                            (into [] (comp (filter found) (map #(assoc (shown %) :text (:text %)))) unchanged))}
         moves (assoc :moves moves)
         (seq results) (assoc :results results)
         (seq parts) (assoc :parts (vec (sort parts)))
         (seq errors) (assoc :errors errors))))))

;; ---------------------------------------------------------------------------
;; Questions

(defn- indexed-contents
  "A function of the paths at an indexed ref that returns their bytes, also when
  their commit has not become a Git object yet, as after `commit-tx`."
  [conn ref]
  (let [db @conn
        view (delay (repo/source-view (atom db) (indexed-commit-id db (or ref (query/current-ref db)))))]
    (fn [path]
      (let [{:keys [db tree]} @view]
        (content/read-by-id (atom db) (:content (tree path)))))))

(defn- lines-of
  "The `rows` of a file with the `:line` of each, where the file is text."
  [[[[path _] rows] ^bytes payload]]
  (let [file (String. payload "UTF-8")
        lines (cond
                (read/clojure-file? path)
                (reduce (fn [lines {:keys [text line]}]
                          (update lines text #(or % line)))
                        {} (read/slices file))
                ;; Like Office documents.
                (str/includes? file "\u0000") {}
                :else (text-lines file (map :text rows)))]
    (mapv (fn [row]
            (let [line (lines (:text row))]
              (cond-> (dissoc row :blob)
                (or line (read/clojure-file? path)) (assoc :line line))))
          rows)))

(defn- locate
  "Add the `:line` of each form to `rows` with a `:path`, `:blob` and `:text`,
  where the file is text, by reading the files."
  [conn {:keys [ref object-store read]} rows]
  (let [contents (indexed-contents conn ref)]
    (store/with-store
      (or object-store conn)
      (fn [object-store]
        (let [payload (fn [[[path blob] :as file]]
                        [file (or (if read (read path) (or (store/read-payload object-store blob) (contents path)))
                                  (byte-array 0))])]
          (into []
                (comp
                 ;; Not all files at once in memory, and read by this thread alone.
                 (partition-all 64)
                 (mapcat #(on-threads lines-of (mapv payload %)))
                 cat)
                (group-by (juxt :path :blob) rows)))))))

(defn- places-at
  "`{form [{:path :blob :file}]}` of all forms at a ref, by the files they are in."
  [db ref-name]
  (reduce (fn [found [form place]] (update found form (fnil conj []) place))
          {}
          (into [] cat
                (on-threads
                 (fn [files]
                   (into [] (mapcat (fn [[file path blob]]
                                      (let [place {:path path :blob blob :file file}]
                                        (map (fn [{form :v}] [form place]) (d/datoms db :eavt file :code.file/forms)))))
                         files))
                 (partition-all 32 (sort (d/q '[:find ?file ?path ?blob :in $ ?name
                                                :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
                                                [?file :code.file/path ?path] [?file :code.file/blob ?blob]]
                                              db ref-name)))))))

(defn- places-of
  "What `places-at` has for `forms`, which may be at other refs or in history."
  [db ref-name forms]
  (if (< 100 (count forms))
    (select-keys (places-at db ref-name) forms)
    (let [ref (:db/id (d/entity db [:code.ref/name ref-name]))
          value (fn [entity attribute] (:v (first (d/datoms db :eavt entity attribute))))]
      (into {} (for [form forms
                     :let [places (for [{file :e} (d/datoms db :avet :code.file/forms form)
                                        :when (= ref (value file :code.file/ref))]
                                    {:path (value file :code.file/path) :blob (value file :code.file/blob) :file file})]
                     :when (seq places)]
                 [form (vec places)])))))

(defn- with-lines
  "`rows` with a `:form`, a `:hash` and what `places-at` says, with the `:line` where
  the file is text."
  [conn {:keys [brief?] :as opts} rows]
  (let [db @conn
        blobs (into {} (map (juxt :file :blob)) rows)
        lines (into {} (map (fn [{:keys [e v]}] [e (unpack-lines (blobs e) v)]))
                    (if (< 20 (count blobs))
                      (filter (comp blobs :e) (d/datoms db :aevt :code.file/lines))
                      (mapcat #(d/datoms db :aevt :code.file/lines %) (keys blobs))))
        known? (comp some? lines :file)
        [known unknown] ((juxt filter remove) known? rows)
        shown #(dissoc % :form :hash :file :blob)]
    (into (mapv (fn [{:keys [path file hash] :as row}]
                  (let [line ((lines file) hash)]
                    (cond-> (shown row)
                      (or line (read/clojure-file? path)) (assoc :line line))))
                known)
          ;; Written by a version that did not store lines.
          (when (seq unknown)
            (let [text (if brief?
                         #(:v (first (d/datoms db :eavt (:form %) :code.form/text)))
                         :text)]
              (map #(cond-> (shown %) brief? (dissoc :text))
                   (locate conn opts (map #(assoc % :text (text %)) unknown))))))))

(defn- shown-forms
  "Rows with a `:form` as those of `definitions`, one for each file it is in."
  [conn places rows {:keys [brief?] :as opts}]
  (let [db @conn
        stored (if brief?
                 (listings db (into #{} (map :form) rows))
                 (into {} (comp cat (map (fn [{:keys [db/id] :code.form/keys [hash text kind name ns defines]}]
                                           [id {:hash hash :text text :kind kind :name name :ns ns :defines defines}])))
                       (on-threads
                        #(d/pull-many db [:db/id :code.form/hash :code.form/text :code.form/kind :code.form/name :code.form/ns
                                          [:code.form/defines :limit nil]] %)
                        ;; Neighbours are stored together.
                        (partition-all 64 (sort (distinct (map :form rows)))))))]
    (with-lines conn opts
      (for [{:keys [form] :as row} rows
            :let [found (update (stored form) :defines #(vec (sort %)))]
            place (places form)]
        (merge place found row)))))

(defn- forms-with [conn attribute values opts]
  (let [db @conn
        forms (into #{} (comp (mapcat #(d/datoms db :avet attribute %)) (map :e)) values)
        places (places-of db (or (:ref opts) (repo/current-ref conn)) forms)]
    (vec (sort-by (juxt :path :line)
                  (shown-forms conn places (map #(hash-map :form %) (keys places)) opts)))))

(defn- meanings
  "What names stand for at a ref: a function of a name that returns a set of
  those that are defined, or others if none is; the `:renamed` pairs;
  `:instead`, a function of a name that returns all that may stand for it by one
  alias; and all names that are `:used`, by their ends. Nil if no name stands for
  another."
  [db ref-name]
  (when (d/entity db :code.form/aliases)
    (when-let [ref (:db/id (d/entity db [:code.ref/name ref-name]))]
      (let [here? (fn [form]
                    (some (fn [{:keys [e]}] (seq (d/datoms db :eavt e :code.file/ref ref)))
                          (d/datoms db :avet :code.file/forms form)))
            defined? (memoize (fn [name] (boolean (or (some #(here? (:e %)) (d/datoms db :avet :code.form/defines name))
                                                    ;; A link to a file, or to a place in it.
                                                      (d/entity db [:code.file/id (file-id ref-name (first (str/split name #"#" 2)))])))))
            pairs (scan db :code.form/aliases
                        (comp (partition-by :e) (filter #(here? (:e (first %)))) cat (map (comp alias/->pair :v))))
            aliases (reduce (fn [found [name target]] (update found name (fnil conj #{}) target)) {} pairs)]
        (when (seq pairs)
          {:meaning (memoize (fn [name]
                               (let [names (alias/resolve-name aliases defined? name)]
                                 (or (not-empty (into #{} (filter defined?) names)) names))))
           :renamed (remove (fn [[name]] (str/ends-with? name "*")) pairs)
           :instead (let [plain #(str/replace % #"\*$" "")
                          names (reduce (fn [found [name target]]
                                          (update found (plain target) (fnil conj #{}) (plain name)))
                                        {} pairs)]
                      (fn [name]
                        (for [i (range 1 (inc (count name)))
                              other (names (subs name 0 i))]
                          (str other (subs name i)))))
           :used (delay (group-by alias/last-part
                                  (into #{} (scan db :code.form/uses (comp (map :v) (distinct))))))})))))

(defn- max-names
  "Names can stand for one without end, like `job.add().add()`. Above this many
  for `wanted`, only those that are used are looked at, for which all are read."
  [wanted]
  (min 2000 (+ 100 (* 10 (count wanted)))))

(defn- used-names
  "The names in use that `means?` holds for, which stand for one of `wanted`."
  [{:keys [renamed used]} wanted means?]
  ;; A thing under another name may end differently.
  (let [endings (loop [endings (into #{} (map alias/last-part) wanted)]
                  (let [more (into endings (comp (filter (fn [[_ target]] (endings (alias/last-part target))))
                                                 (filter (comp means? first))
                                                 (map (comp alias/last-part first)))
                                   renamed)]
                    (if (= more endings) endings (recur more))))]
    (into #{} (comp (mapcat @used) (filter means?)) endings)))

(defn- names-for
  "The names under which forms use what any of `names` stands for."
  [{:keys [meaning instead] :as meanings} names]
  (let [wanted (cond-> (set names) meaning (into (mapcat meaning) names))
        limit (max-names wanted)
        means? (fn [name] (some wanted (meaning name)))]
    (if-not meaning
      wanted
      ;; What stands for a name by several aliases does so by each of them.
      (loop [names wanted fresh wanted]
        (let [others (into #{} (comp (mapcat instead) (remove names) (take limit)) fresh)
              fresh (into #{} (filter means?) others)]
          (cond
            (empty? others) names
            (< limit (+ (count names) (count others))) (into wanted (used-names meanings wanted means?))
            (empty? fresh) names
            :else (recur (into names fresh) fresh)))))))

(defn- generated-at
  "What `geschichte.code.generated` knows of the forms at a ref, those in `places`."
  [db places listed]
  (let [clojure? (fn [form] (some (comp read/clojure-file? :path) (places form)))
        present (into #{} (filter clojure?) (keys places))
        here (filter (comp present :e))
        of (memoize (fn [form] (let [{:keys [kind defines ns]} (listed form)] {:kind kind :names (set defines) :ns ns})))
        uses-of (memoize (fn [form] (into [] (map :v) (d/datoms db :eavt form :code.form/uses))))
        by-value (fn [attribute] (reduce (fn [found [form value]] (update found value (fnil conj []) form)) {}
                                         (scan db attribute (comp here (map (juxt :e :v))))))
        called (by-value :code.form/defines)
        ns-forms (fn [ns] (filter #(= :ns (:kind (of %))) (called ns)))]
    (generated/generated
     {:used (into #{} (scan db :code.form/uses (comp here (map :v) (distinct))))
      :called called :of of :uses-of uses-of
      :namespace? (memoize (comp boolean seq ns-forms))
      :requires (memoize (fn [ns] (into #{} (mapcat uses-of) (ns-forms ns))))
      :forms-in #(into [] (comp (map :e) (filter present)) (d/datoms db :avet :code.form/ns %))
      :text (fn [form] (:v (first (d/datoms db :eavt form :code.form/text))))})))

(defn- type-definition?
  "Whether `kind` is `deftype`, `defrecord` or a macro named after them."
  [kind]
  (boolean (and kind (re-find #"^def(type|record)" (name kind)))))

(defn- code-at
  "The forms at a ref, and who uses whom: `:places` has the `:path` and `:blob` of
  the files that a form is in, and `:generated`, a delay, what macros are taken to
  define. The others are functions, which look up what they are asked for: `:about`
  returns the `:kind`, `:name` and `:ns` of a form, its first line as the `:summary` and
  the `:names` by which it is used, `:uses-of` the names it uses, and `:text`; `:users`
  the forms that use any of some names, `:called` those that define a name, and
  `:forms-in` those in a namespace."
  [db ref-name]
  (let [places (places-at db ref-name)
        meanings (meanings db ref-name)
        ;; All of them once some were asked for.
        all (delay (listings db (set (keys places))))
        asked (atom 0)
        listed (fn [form] (if (< 20 (long (swap! asked inc))) (@all form) ((listings db #{form}) form)))
        forms-by (fn [attribute value] (into #{} (comp (map :e) (filter places)) (d/datoms db :avet attribute value)))]
    {:places places
     :meaning (or (:meaning meanings) hash-set)
     :generated (delay (generated-at db places listed))
     :about (memoize
             (fn [form]
               (let [{:keys [kind name ns defines summary]} (listed form)]
                 {:kind kind :name name :ns ns :summary summary
                  :names (if (= :defmethod kind)
                           ;; A method is used through its multimethod.
                           (into #{} (comp (map :v) (filter #(str/ends-with? % (str "/" name)))) (d/datoms db :eavt form :code.form/uses))
                           (set defines))})))
     :called #(forms-by :code.form/defines %)
     :uses-of (fn [form] (map :v (d/datoms db :eavt form :code.form/uses)))
     :forms-in #(forms-by :code.form/ns %)
     :text (fn [form] (:v (first (d/datoms db :eavt form :code.form/text))))
     :users (fn [names]
              (into (into #{} (mapcat #(forms-by :code.form/keywords %)) (filter keyword? names))
                    (mapcat #(forms-by :code.form/uses %))
                    (names-for meanings (remove keyword? names))))}))

(defn definitions
  "Where `var` (\"namespace/name\", or a namespace) is defined at an indexed ref:
  maps with `:path`, `:line`, `:kind`, `:name`, `:ns`, `:text` and all that the
  form `:defines`. A name that stands for another, as Python names do that a
  package takes over from its modules, is defined where the other one is.
  Options are `:ref` and `:object-store` as in `index!`, `:read` as in
  `index-files!`, and `:brief?`, which is faster for many: then there is no `:text`,
  but its first line as `:summary`.

  Where no form defines a Clojure name, those are returned that may do so with a
  macro, with `:generated? true`: see `geschichte.code.generated`."
  ([conn var] (definitions conn var nil))
  ([conn var opts]
   (let [name (str var)
         ref (or (:ref opts) (repo/current-ref conn))
         {:keys [meaning]} (meanings @conn ref)
         found (forms-with conn :code.form/defines (if meaning (meaning name) [name]) opts)]
     (if (or (seq found) (not (str/includes? name "/")) (empty? (d/datoms @conn :avet :code.form/uses name)))
       found
       (let [{:keys [places generated]} (code-at @conn ref)
             makers (into #{} (comp (filter #(contains? (:names %) name)) (map :by)) (:made @generated))]
         (vec (sort-by (juxt :path :line)
                       (shown-forms conn places (map #(hash-map :form % :generated? true) makers) opts))))))))

(defn unresolved
  "The Clojure forms that use names which should be in a namespace here, but which
  nothing defines, nor any macro that is called there. As in `definitions`, with these
  names as `:unresolved`. They are wrong, or of what the analysis does not see, such as
  `intern` in a function: who uses them is then missing in `impact` and `affected`.
  Takes the options of `definitions`."
  ([conn] (unresolved conn nil))
  ([conn opts]
   (let [db @conn
         {:keys [places generated]} (code-at db (or (:ref opts) (repo/current-ref conn)))
         rows (reduce (fn [found [form name]] (update found form (fnil conj (sorted-set)) name)) {}
                      (for [name (:unknown @generated) {form :e} (d/datoms db :avet :code.form/uses name) :when (places form)] [form name]))]
     (vec (sort-by (juxt :path :line)
                   (shown-forms conn places (map (fn [[form names]] {:form form :unresolved names}) rows) opts))))))

(defn uses
  "The top-level forms that refer to `var` (\"namespace/name\", a namespace that
  is required, or a qualified keyword) at an indexed ref, as in `definitions`,
  by whatever name."
  ([conn var] (uses conn var nil))
  ([conn var opts]
   (if (keyword? var)
     (forms-with conn :code.form/keywords [var] opts)
     (forms-with conn :code.form/uses
                 (names-for (meanings @conn (or (:ref opts) (repo/current-ref conn))) [(str var)]) opts))))

(defn- change-rows
  "`rows` of changes, `{:id :before :after}`, with their commits."
  [db rows]
  (map (fn [row {:keys [code.change/path code.change/commit]}]
         (let [{:geschichte.commit/keys [git-oid time author message]} commit]
           (merge {:commit git-oid :time time :author author :message message :path path} row)))
       rows
       (d/pull-many db [:code.change/path
                        {:code.change/commit
                         [:geschichte.commit/git-oid :geschichte.commit/time
                          :geschichte.commit/author :geschichte.commit/message]}]
                    (map :id rows))))

(defn- changed-forms
  "`{change form}` of the changes that have a form defining `var` as `attribute`."
  [db attribute var]
  (into {} (d/q '[:find ?change (pull ?form [:code.form/text :code.form/kind :code.form/name
                                             [:code.form/defines :limit nil]])
                  :in $ ?attribute ?var
                  :where [?form :code.form/defines ?var] [?change ?attribute ?form]]
                db attribute var)))

(defn- file-changes
  "The changes of a file up to a commit, the last first: those that led to what
  it is there, not those of a branch whose version a merge did not take."
  [db path commit]
  (let [changes (into {} (d/q '[:find ?commit ?change :in $ ?path
                                :where [?change :code.change/path ?path] [?change :code.change/commit ?commit]]
                              db path))
        value (fn [entity attribute] (:v (first (d/datoms db :eavt entity attribute))))]
    (loop [commit commit found []]
      (if-not commit
        found
        (let [change (changes commit)]
          (recur (or (when change (value change :code.change/parent))
                     (value commit :geschichte.commit/first-parent)
                     (value commit :geschichte.commit/parents))
                 (cond-> found change (conj change))))))))

(defn- history-of-place
  "The history of a name that is a position, along with what moved."
  [db {:keys [follow undo]} path var commit]
  (let [changes (file-changes db path commit)
        added (memoize #(changed-forms db :code.change/added %))
        removed (memoize #(changed-forms db :code.change/removed %))
        ;; What was in a place after the first of these changes.
        form-after (fn [changes var]
                     (some (fn [change]
                             (cond ((added var) change) [(stored-form ((added var) change))]
                                   ((removed var) change) [nil]))
                           changes))
        text #(:text (first %))]
    (loop [[change & earlier] changes var var rows ()]
      (if-not change
        (change-rows db rows)
        (let [moves (some-> (:v (first (d/datoms db :eavt change :code.change/moves))) edn/read-string)
              back (when moves
                     ((follow (undo moves)) {:kind :value :name (subs var (inc (count path))) :text "" :defines #{var}}))
              was (cond (nil? moves) var (:gone back) nil :else (first (:defines back)))]
          (if-not (or moves ((added var) change) ((removed var) change))
            (recur earlier var rows)
            (let [after (text (form-after (cons change earlier) var))
                  [old] (when was (form-after earlier was))
                  {:keys [broken] :as old} (if (and old moves) ((follow moves) old) old)
                  rows (cond-> rows
                         (or broken (not= (:text old) after))
                         (conj {:id change :name (subs var (inc (count path))) :before (:text old) :after after}))]
              (if was
                (recur earlier was rows)
                (change-rows db rows)))))))))

(defn history
  "The commits that changed the definition of `var` (\"namespace/name\"), a
  commit after its ancestors: maps with `:commit` (Git OID), `:time`, `:author`,
  `:message`, `:path`, and the text `:before` and `:after`, where nil says that it
  did not exist.

  A name like \"budget.xlsx#Budget!B8\" is a place, and what is there may have
  been elsewhere before a row was inserted. With the `:readers` of the index,
  this is the history of what is in that place at `:ref` (the current branch by
  default), wherever it was: `:name` is its name after each commit. A formula
  `:before` then is as the move alone would have left it. Without them it is
  that of the place, on all indexed branches."
  ([db var] (history db var nil))
  ([db var {:keys [readers ref]}]
   (let [var (str var)
         readers (by-extension readers)
         path (first (for [i (range (count var))
                           :when (and (= \# (.charAt ^String var i)) (:follow (reader-for readers (subs var 0 i))))]
                       (subs var 0 i)))]
     (vec
      (if path
        (some->> (get-in (d/entity db [:code.ref/name (or ref (query/current-ref db))]) [:code.ref/commit :db/id])
                 (history-of-place db (reader-for readers path) path var)
                 (map #(dissoc % :id)))
        (let [[before after] (map #(changed-forms db % var) [:code.change/removed :code.change/added])]
          (->> (into (set (keys before)) (keys after))
               (map (fn [id] {:id id :before (:code.form/text (before id)) :after (:code.form/text (after id))}))
               ;; Only what its names mean changed, not the definition.
               (remove (fn [{:keys [before after]}] (= before after)))
               ;; `index!` stores what a commit did after what its ancestors did.
               ;; Times don't tell: a rebase keeps those of the authors.
               (sort-by :id)
               (change-rows db)
               (map #(dissoc % :id)))))))))

(defn- prose?
  "Whether a file mentions names rather than uses them."
  [path]
  (boolean (re-find #"(?i)\.(md|markdown|pdf)$" path)))

(defn test-file?
  "Whether `path` is that of a test, by the customs of its language."
  [path]
  (boolean (re-find #"(^|/)(tests?|__tests__)/|[_.-]test\.\w+$|[_.-]spec\.[cm]?[jt]sx?$|(^|/)test_[^/]*$|Tests?\.java$" path)))

(defn- as-a-whole
  "The names in `names` and those that belong to them: the constructors of a
  type and the methods of a protocol."
  [{:keys [about called]} names]
  (into (set names)
        (comp (mapcat called) (map about)
              (filter (fn [{:keys [kind name] :as form}]
                        (and (or (type-definition? kind) (#{:defprotocol :definterface} kind))
                             (some #(and (contains? names %) (str/ends-with? % (str "/" name))) (:names form)))))
              (mapcat :names))
        names))

(defn- passes-on
  "The names by which others are affected when what a form uses changes: those that it
  defines, and of what implements a protocol that is defined here, the methods in it,
  since who calls these may get there. What mentions a type, such as a type hint, does
  not depend on how its methods work; what makes one does, by its function `->Name`, or
  see `making`."
  [{:keys [about called uses-of text]} form]
  (let [{:keys [kind name names]} (about form)
        type? (type-definition? kind)
        methods (when (or type? (#{:extend-type :extend-protocol :extend} kind))
                  (let [methods (into #{} (comp (mapcat called) (map about) (filter (comp #{:defprotocol :definterface} :kind))
                                            ;; Not the protocol itself, which all that implement it mention.
                                                (mapcat (fn [{:keys [name names]}] (remove #(str/ends-with? % (str "/" name)) names))))
                                      (uses-of form))]
                    (when (seq methods)
                      (let [there (set (re-seq #"[^\s()\[\]{}\"';:@^`~,]+" (text form)))]
                        (filter #(there (second (str/split % #"/" 2))) methods)))))]
    (cond-> (if type? (remove #(str/ends-with? % (str "/" name)) names) names)
      (seq methods) (into methods))))

(defn- making
  "The forms that make an instance of the type that `form` defines, as `(Name. 1)`,
  among those that mention it."
  [{:keys [about users text]} form]
  (let [{:keys [kind name names]} (about form)]
    (when (and name (type-definition? kind))
      (let [call (re-pattern (str "\\((?:[^\\s()]*[./])?" (java.util.regex.Pattern/quote name) "\\.[\\s)]|\\(new\\s+(?:[^\\s()]*[./])?" (java.util.regex.Pattern/quote name) "[\\s)]"))]
        (filter #(re-find call (text %)) (users (into #{} (filter #(str/ends-with? % (str "/" name))) names)))))))

(defn- tests-with
  "The tests that a form gives fixtures: all in the namespace."
  [{:keys [about forms-in]} form]
  (let [{:keys [kind ns]} (about form)]
    (when (= :use-fixtures kind)
      (filter #(some-> (:kind (about %)) name (str/starts-with? "deftest")) (forms-in ns)))))

(defn- made-of
  "The names that macros make of what defines one of `names`, or anyhow with one of
  the forms that are `itself` what changed: `{form names}`, see
  `geschichte.code.generated`."
  [{:keys [generated]} names itself]
  (into {} (for [{:keys [by same forms for-same] made :names} (:made @generated)
                 :let [any? (fn [forms] (some #(contains? forms %) itself))
                       made (cond (any? for-same) made
                                  :else (into (set (when (any? forms) (remove same made)))
                                              (keep (fn [[name others]] (when (some names others) name)))
                                              same))]
                 :when (seq made)]
             [by made])))

(defn- reached
  "Those that a change of `names` may affect, as `impact` returns them, after the
  `rows` for the forms that are `itself` what changed."
  [conn {:keys [places about users generated] :as code} start itself rows opts]
  (let [namespace-of #(first (str/split % #"/" 2))
        prose-only? (fn [form] (every? (comp prose? :path) (places form)))]
    (loop [distance 1 names (into start (mapcat #(passes-on code %)) itself) seen-names names forms itself seen itself rows (vec rows)]
      (let [made (made-of code names (when (= 1 distance) itself))
            found (into #{} (comp cat (remove seen) (if (= 1 distance) identity (remove prose-only?)))
                        [(users names) (keys made) (mapcat (fn [form] (concat (making code form) (tests-with code form))) forms)])
            next-names (into #{} (comp cat (remove seen-names))
                             [(eduction (remove prose-only?) (mapcat #(passes-on code %)) found) (eduction cat (vals made))])
            rows (into rows (map (fn [form] {:form form :distance distance})) found)]
        (if (or (seq found) (seq next-names))
          (recur (inc distance) next-names (into seen-names next-names) found (into seen found) rows)
          (let [rows (vec (sort-by (juxt :distance :path :line) (shown-forms conn places rows opts)))
                namespaces (into (into #{} (map :ns) rows) (map namespace-of) (remove keyword? start))]
            (with-meta rows {:unknown (into (sorted-set) (filter (comp namespaces namespace-of)) (:unknown @generated))})))))))

(defn impact
  "The forms that a change of `var` may affect: those that `uses` finds, those
  that use what these define, and so on. Maps as in `definitions` with the
  `:distance`, 1 for what uses `var` itself, and the nearest first.

  A type includes its constructors, a protocol its methods, and a method of a
  multimethod affects who calls that. What implements a protocol that is defined here
  affects who calls the methods in it, by whatever type, and what makes the type, with
  `->Name` or `(Name. …)`, but not who mentions it, as in a hint. A fixture affects all
  tests of its namespace. Documentation that mentions `var` is there, but not what
  refers to it.

  Names that no form defines are taken to be made by a macro that their namespace
  calls, see `geschichte.code.generated`. Where there is none, as for what a function
  interns, what uses them may be missing: the metadata of the result has those of the
  namespaces in it as `:unknown`, see `unresolved`. Takes the options of `definitions`."
  ([conn var] (impact conn var nil))
  ([conn var opts]
   (let [var (if (keyword? var) var (str var))
         {:keys [called meaning] :as code} (code-at @conn (or (:ref opts) (repo/current-ref conn)))]
     (reached conn code (if (keyword? var) #{var} (as-a-whole code (into #{var} (meaning var))))
              (if (keyword? var) #{} (called var)) [] opts))))

(defn affected
  "What the changes that `changed` returned may affect at a ref, which should be
  what they lead to: the changed forms that are there, with the `:distance` 0, and
  those that `impact` finds for all that these and the removed ones define. That a
  namespace or module itself was edited does not count for those that require it,
  only the changes in it and the forms whose names mean something else by that.
  Has the metadata of `impact`, and takes the options of `definitions`."
  ([conn changes] (affected conn changes nil))
  ([conn changes opts]
   (let [db @conn
         {:keys [places about] :as code} (code-at db (or (:ref opts) (repo/current-ref conn)))
         changes (remove (fn [{:keys [kind after]}] (and after (#{:ns :module} kind))) changes)
         text (fn [form] (:v (first (d/datoms db :eavt form :code.form/text))))
         there (into #{} (comp (filter :after) (map (juxt :path :after))) changes)
         edited (into #{} (map first) there)
         itself (into #{} (keep (fn [[form files]]
                                  (when-let [paths (seq (filter edited (map :path files)))]
                                    (let [text (text form)] (when (some #(there [% text]) paths) form)))))
                      places)
         ;; A method is used through its multimethod, also one that is gone.
         multimethods (for [{:keys [kind name after]} changes :when (and (= :defmethod kind) (not after))
                            {form :e} (d/datoms db :avet :code.form/name name)
                            :when (and (places form) (= :defmulti (:kind (about form))))
                            name (:names (about form))]
                        name)
         names (into (into (set multimethods) (mapcat :defines) changes) (mapcat (comp :names about)) itself)]
     (reached conn code (as-a-whole code names) itself
              (map (fn [form] {:form form :distance 0}) itself) opts))))

(def rules
  "Datalog rules over the index, to use as `%` in queries of your own. `?ref` is
  the name of a ref, \"refs/heads/main\", and a form is its entity.

    (present ?ref ?form)         the form is in a file at the ref
    (uses ?ref ?form ?name)      the form refers to the name
    (affected ?ref ?form ?name)  … or to what a form that does defines, and so on
    (requires ?ref ?ns ?other)   a namespace or module requires another of the ref
    (depends-on ?ref ?ns ?other) … directly or through others

  Give them what is known: they look up the rest from there. `impact` and `uses`
  know more about names, such as those a package has from elsewhere."
  '[[(present ?ref ?form)
     [?at :code.ref/name ?ref] [?file :code.file/ref ?at] [?file :code.file/forms ?form]]
    [(uses ?ref ?form ?name)
     [?form :code.form/uses ?name] (present ?ref ?form)]
    ;; The names by which others are affected. What mentions a type does not
    ;; depend on how its methods work, what makes one by `->Name` does.
    [(passes-on ?form ?name)
     [?form :code.form/defines ?name] [?form :code.form/kind ?kind]
     [(contains? #{:deftype :defrecord} ?kind) ?type]
     (or [(false? ?type)] [(clojure.string/includes? ?name "/->")])]
    [(affected ?ref ?form ?name)
     (uses ?ref ?form ?name)]
    [(affected ?ref ?form ?name)
     (affected ?ref ?user ?name) (passes-on ?user ?via) (uses ?ref ?form ?via)]
    [(namespace-form ?ref ?form ?ns)
     [?form :code.form/defines ?ns] [?form :code.form/kind ?kind]
     [(contains? #{:ns :module} ?kind)] (present ?ref ?form)]
    [(requires ?ref ?ns ?other)
     (namespace-form ?ref ?form ?ns) [?form :code.form/uses ?other]
     [(not= ?ns ?other)] (namespace-form ?ref ?required ?other)]
    [(depends-on ?ref ?ns ?other) (requires ?ref ?ns ?other)]
    [(depends-on ?ref ?ns ?other) (requires ?ref ?ns ?via) (depends-on ?ref ?via ?other)]])

(defn- annotations
  "What `(def ^:private ^{:doc \"…\"} name` has before its name, or nil if `text`,
  the beginning of the form, does not get to it."
  [text name]
  (let [[_ found token] (re-find #"^\(\S+\s+((?:\^(?:\{[^}]*\}|[^\s{]+)\s+)*)(\S*)" text)]
    (when (and token (str/starts-with? token name)) found)))

(defn- last-use
  "The commit that removed the last use of `names`, by another form than those
  that define them, or nil if there never was one."
  [db names]
  (let [own? (fn [form] (some #(names (:v %)) (d/datoms db :eavt form :code.form/defines)))
        ;; `index!` stores what a commit did after what its ancestors did.
        change (->> (for [name names
                          {form :e} (d/datoms db :avet :code.form/uses name)
                          :when (not (own? form))
                          {change :e} (d/datoms db :avet :code.change/removed form)
                          :when (not (prose? (:v (first (d/datoms db :eavt change :code.change/path)))))]
                      change)
                    (reduce max 0))]
    (when (pos? change)
      (first (change-rows db [{:id change}])))))

(defn unused
  "The private Clojure definitions that no other form refers to, as in
  `definitions`. With `:all?` public ones as well, which others may use from
  outside. With `:since?`, `:since` is the commit that removed the last use (`:commit`,
  `:time`, `:author`, `:message` and `:path`), nil if there never was one, by the
  history that `index!` has read. `:tests?` says
  that tests still use it, though it is not in one. Mentions in documentation are
  no uses, and those that only a macro makes are not seen, except for a name that a
  macro is taken to define anew elsewhere.

  Takes the options of `definitions`."
  ([conn] (unused conn nil))
  ([conn {:keys [all? since?] :as opts}]
   (let [db @conn
         {:keys [places about users generated]} (code-at db (or (:ref opts) (repo/current-ref conn)))
         ;; Private ones are not.
         passed-on (if all? (into #{} (comp (mapcat (comp vals :same)) cat) (:made @generated)) #{})
         ;; Without `:defonce`, which is often there for what it does.
         kinds (cond-> #{:defn- :defn :def :defmacro :defmulti}
                 all? (into [:defrecord :deftype :defprotocol]))
         paths (fn [form] (map :path (places form)))
         candidate (fn [form]
                     (let [{:keys [kind names name summary]} (about form)]
                       (when (and (kinds kind) (seq names) (not-any? passed-on names)
                                  (let [annotations (or (annotations summary name)
                                                        (annotations (:v (first (d/datoms db :eavt form :code.form/text))) name)
                                                        "")]
                                    (if all?
                                      ;; Those are called by name, from outside.
                                      (not (or (str/starts-with? name "-") (str/includes? annotations ":export")))
                                      (or (= :defn- kind) (str/includes? annotations ":private")))))
                         (let [users (into #{} (comp (remove #(some names (:names (about %))))
                                                     (remove #(every? prose? (paths %))))
                                           (users names))
                               in-test? #(every? test-file? (paths %))]
                           (cond
                             (empty? users) (cond-> {:form form} since? (assoc :since (last-use db names)))
                             (and (every? in-test? users) (not (in-test? form))) {:form form :tests? true})))))
         candidates (into [] cat
                          (on-threads #(into [] (keep candidate) %)
                                      (partition-all 64 (sort (filter #(some read/clojure-file? (paths %)) (keys places))))))]
     (vec (sort-by (juxt :path :line) (shown-forms conn places candidates opts))))))

(defn- retargeted
  "The forms that read the same in both versions of a file while names in them mean
  something else, as after an edit of the `ns` form, as `:changes` of `diff`."
  [old new]
  (let [like (juxt :kind :name :defines :text)
        meant (juxt (comp set :uses) (comp set :keywords))
        before (reduce (fn [found form] (update found (like form) (fnil conj #{}) (meant form))) {} (:forms old))]
    (for [{:keys [text line] :as form} (:forms new)
          :let [old (before (like form))]
          :when (and old (not (old (meant form))) (not (#{:ns :module} (:kind form))))]
      (cond-> (assoc (shown form) :before text :after text :change :retargeted) line (assoc :line line)))))

(defn- call?
  "Whether a form without a name does something, rather than set up the reading."
  [{:keys [kind]}]
  (and kind (not (#{:ns :in-ns :require :use :import :refer-clojure :comment :quote :declare :set!} kind))))

(defn changed
  "The definitions that differ between two versions of the files. Each is a commit,
  given as its Git OID, nil for an empty tree, or files that are in none, as
  `{:files {path blob} :read (fn [path] bytes)}`, for instance with what
  `indexed-files` returns. Maps with

    :change   `:added`, `:edited`, `:moved` to another file, `:removed`, or
              `:retargeted` when only what its names mean differs
    :path     where it is now, or was if it is `:removed`, with the `:line` and,
              if it was in another file, that as `:from`
    :before   the texts, nil for none
    :after
    :kind, :name, :defines

  Calls at the top of a Clojure file, like `(extend-type T …)` or of a macro that
  defines something, are there without a `:name`. When edited one was removed and
  another added.

  Reads the files themselves, so the commits need no index. Options are
  `:readers` and `:object-store` as in `index!`, and `:wanted?`, a predicate of
  the paths to look at."
  ([conn from to] (changed conn from to nil))
  ([conn from to {:keys [object-store wanted?] :or {wanted? (constantly true)} :as opts}]
   (let [readers (options->readers opts)
         wanted? #(and (reader-for readers %) (wanted? %))]
     (store/with-store
       (or object-store conn)
       (fn [object-store]
         (let [tree #(when % (:tree (reachable/commit object-store %)))
               differing (if (some map? [from to])
                           (let [files (fn [version]
                                         (if (map? version)
                                           (into {} (filter (comp wanted? key)) (:files version))
                                           (update-vals (changed-files object-store wanted? nil (tree version)) second)))
                                 [before after] (map files [from to])]
                             (into {} (for [path (into (set (keys before)) (keys after))
                                            :let [both [(before path) (after path)]] :when (apply not= both)]
                                        [path both])))
                           (changed-files object-store wanted? (tree from) (tree to)))
               payload (fn [version path blob]
                         (when blob
                           (if (map? version)
                             ((:read version) path)
                             (store/read-payload-within object-store blob (most-bytes (reader-for readers path))))))
               rows (into []
                          (comp
                           ;; Not all files at once in memory, and read by this thread alone.
                           (partition-all 256)
                           (map (fn [files] (mapv (fn [[path [old new]]] [path new (payload from path old) (payload to path new)]) files)))
                           (mapcat #(on-threads (fn [[path blob before after]]
                                                  (let [reader (reader-for readers path)
                                                        [old new] (read-versions reader path before after)]
                                                    (into [] (comp (filter (if (read/clojure-file? path) (some-fn :name call?) :name)) (map (fn [change] (assoc change :path path :blob blob))))
                                                          (concat (:changes (compare-versions reader old new))
                                                                  (when (and old new) (retargeted old new))))))
                                                %))
                           cat)
                          (sort-by key differing))
               ;; What is gone from one file may be in another.
               id (fn [{:keys [kind name defines before after]}]
                    (cond (seq defines) [kind defines]
                          (nil? name) [kind (or after before)]))
               gone (into {} (comp (remove :after) (filter id) (map (juxt id identity))) rows)
               came (into #{} (comp (remove :before) (keep id)) rows)
               rows (for [{:keys [before after] :as row} rows
                          :let [origin (when-not before (gone (id row)))]
                          :when (or after (not (came (id row))))]
                      (cond
                        (:change row) row
                        origin (assoc row :from (:path origin) :before (:before origin)
                                      :change (if (= after (:before origin)) :moved :edited))
                        (nil? before) (assoc row :change :added)
                        (nil? after) (assoc row :change :removed)
                        :else (assoc row :change :edited)))
               [unplaced placed] ((juxt filter remove) #(and (:after %) (not (:line %))) rows)
               located (locate conn (cond-> {:object-store object-store} (map? to) (assoc :read (:read to)))
                               (map #(assoc % :text (:after %)) unplaced))]
           (vec (sort-by (juxt :path :line)
                         (concat (map #(dissoc % :text) located) (map #(dissoc % :blob) placed))))))))))
