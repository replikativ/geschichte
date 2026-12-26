(ns geschichte.git.local-objects
  "Reads objects where Git has them, in the packs and loose files of a repository,
  without importing it. `open` returns an object store for `geschichte.git.store`
  whose objects are those."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [geschichte.git.cache :as cache]
            [geschichte.git.local :as local]
            [geschichte.git.object :as object]
            [geschichte.git.pack-read :as pack-read]
            [geschichte.git.pack-source :as pack-source]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store])
  (:import [java.io File]
           [java.nio ByteBuffer MappedByteBuffer]
           [java.nio.channels FileChannel FileChannel$MapMode]
           [java.nio.file OpenOption StandardOpenOption]))

(set! *warn-on-reflection* true)

(def ^:private block-size (* 256 1024))

(defn- channel ^FileChannel [^File file]
  (FileChannel/open (.toPath file) (into-array OpenOption [StandardOpenOption/READ])))

(defrecord FileSource [^FileChannel file size cache id]
  pack-source/PackSource
  (source-size [_] size)
  (read-range [_ offset length]
    (let [out (ByteBuffer/allocate (int length))]
      (loop [position (long offset)]
        (when (.hasRemaining out)
          (let [n (.read file out position)]
            (when (neg? n)
              (throw (ex-info "Pack range is outside the file" {:offset offset :length length :source-size size})))
            (recur (+ position n)))))
      (.array out)))
  (read-window [this offset max-length]
    (let [offset (long offset)
          block (quot offset (long block-size))
          start (* block (long block-size))
          _ (when-not (< -1 offset (long size))
              (throw (ex-info "Pack window is outside the file" {:offset offset :source-size size})))
          ^bytes bytes (cache/chunk! cache [id block]
                                     #(pack-source/read-range this start (min (long block-size) (- (long size) start))))
          local (- offset start)]
      {:bytes bytes :offset (int local) :length (int (min (long max-length) (- (alength bytes) local)))})))

;; ---------------------------------------------------------------------------
;; The index beside a pack

(defn- open-index
  "The index in `file` as functions of an OID or its beginning."
  [^File file oid-size]
  (with-open [channel (channel file)]
    (let [size (.size channel)
          _ (when (< Integer/MAX_VALUE size) (throw (ex-info "The index of a Git pack is too large" {:file (str file)})))
          ^MappedByteBuffer buffer (.map channel FileChannel$MapMode/READ_ONLY 0 size)
          _ (when-not (and (= (unchecked-int 0xff744f63) (.getInt buffer 0)) (= 2 (.getInt buffer 4)))
              (throw (ex-info "Unknown format of the index of a Git pack" {:file (str file)})))
          fanout (fn ^long [^long byte] (if (neg? byte) 0 (.getInt buffer (+ 8 (* 4 byte)))))
          n (long (fanout 255))
          oid-size (long oid-size)
          oids 1032
          offsets (+ oids (* n (+ oid-size 4)))
          large (+ offsets (* 4 n))
          oid-at (fn [^long i]
                   (let [bytes (byte-array oid-size)]
                     (dotimes [k oid-size] (aset bytes k (.get buffer (int (+ oids (* i oid-size) k)))))
                     (object/bytes->hex bytes)))
          ;; The first that is not before `prefix`.
          from (fn [^String prefix]
                 (let [byte (Integer/parseInt (subs prefix 0 2) 16)]
                   (loop [low (long (fanout (dec byte))) high (long (fanout byte))]
                     (if (< low high)
                       (let [middle (quot (+ low high) 2)]
                         (if (neg? (compare (oid-at middle) prefix)) (recur (inc middle) high) (recur low middle)))
                       low))))]
      {:offset-of (fn [oid]
                    (let [i (long (from oid))]
                      (when (and (< i n) (= oid (oid-at i)))
                        (let [offset (.getInt buffer (int (+ offsets (* 4 i))))]
                          (if (neg? offset)
                            (.getLong buffer (int (+ large (* 8 (bit-and 0x7fffffff offset)))))
                            offset)))))
       :starting-with (fn [prefix]
                        (take-while #(str/starts-with? % prefix) (map oid-at (range (from prefix) n))))})))

(defn- open-packs
  "The packs in `directories` that `known` does not have, added to it, by path."
  [known directories oid-size cache]
  (reduce (fn [known ^File index]
            (let [path (.getPath index)
                  pack (io/file (str (subs path 0 (- (count path) 4)) ".pack"))]
              (if (or (known path) (not (.isFile pack)))
                known
                (let [file (channel pack)]
                  (assoc known path (assoc (open-index index oid-size)
                                           :source (->FileSource file (.size file) cache path)
                                           :resolved (pack-read/resolution-cache (cache/resolution-limit cache))))))))
          known
          (for [directory directories
                ^File file (.listFiles (io/file directory "pack"))
                :when (str/ends-with? (.getName file) ".idx")]
            file)))

(defn- without-parents
  "A shallow clone has the commit but not its parents."
  ^bytes [^bytes payload]
  (let [text (String. payload "ISO-8859-1")
        [head message] (str/split text #"\n\n" 2)]
    (.getBytes (str (str/join "\n" (remove #(str/starts-with? % "parent ") (str/split-lines head))) "\n\n" message) "ISO-8859-1")))

(defn open
  "An object store over `conn`, which takes what others record about these objects,
  with the objects of the Git `repository`, as `local/discover` returns it. What
  Git adds later is found. Close it with `store/close!` when done."
  [conn repository]
  (let [format (local/object-format (local/read-config repository))
        oid-size (case format :sha1 20 :sha256 32)
        directories (local/object-directories repository)
        opened (store/open conn)
        cache (:cache opened)
        packs (atom {})
        shallow (delay (let [file (io/file (:common-dir repository) "shallow")]
                         (if (.isFile file) (set (str/split-lines (slurp file))) #{})))
        loose (fn [oid]
                (some (fn [directory]
                        (let [file (io/file directory (subs oid 0 2) (subs oid 2))]
                          (when (.isFile file) (second (local/parse-loose file oid format)))))
                      directories))]
    (letfn [(packed [oid]
              (some (fn [{:keys [offset-of source resolved]}]
                      (when-let [offset (offset-of oid)]
                        (pack-read/resolve-at source offset {:object-format format :cache resolved :max-depth 4096
                                                             :resolve-ref found})))
                    (vals @packs)))
            (found [oid]
              (or (packed oid)
                  (loose oid)
                  ;; Git may have packed it since.
                  (let [before (count @packs)]
                    (when (< before (count (swap! packs open-packs directories oid-size cache)))
                      (packed oid)))))]
      (assoc opened
             :directories directories
             :packs packs
             :elsewhere (fn [oid]
                          (when-let [{:keys [type payload]} (found oid)]
                            {:geschichte.git.object/oid oid
                             :geschichte.git.object/type type
                             :payload (if (and (= :commit type) (contains? @shallow oid)) (without-parents payload) payload)}))
             :release (fn [] (doseq [{:keys [source]} (vals @packs)] (.close ^FileChannel (:file source))))))))

(defn starting-with
  "The OIDs of the objects in a store that `open` returned that begin with `prefix`,
  of at least four digits."
  [{:keys [directories packs elsewhere]} prefix]
  ;; Opens the packs that there are now.
  (elsewhere (apply str (repeat 40 "0")))
  (into (sorted-set)
        (concat (mapcat #((:starting-with %) prefix) (vals @packs))
                (for [directory directories
                      ^File file (.listFiles (io/file directory (subs prefix 0 2)))
                      :let [oid (str (subs prefix 0 2) (.getName file))]
                      :when (str/starts-with? oid prefix)]
                  oid))))

;; ---------------------------------------------------------------------------
;; Revisions

(defn- ref-oid
  "The object that a name of a ref means, by the order in which Git looks."
  [refs name]
  (some #(:oid (refs %))
        [name (str "refs/" name) (str "refs/tags/" name) (str "refs/heads/" name)
         (str "refs/remotes/" name) (str "refs/remotes/" name "/HEAD")]))

(defn- upstream [repository refs branch]
  (let [config (local/read-config repository)
        branch (or (not-empty branch)
                   (some-> (get-in refs ["HEAD" :attributes :symref-target]) (str/replace #"^refs/heads/" "")))
        remote (get config (str "branch." (str/lower-case (str branch)) ".remote"))
        merge (get config (str "branch." (str/lower-case (str branch)) ".merge"))]
    (when (and remote merge)
      (ref-oid refs (if (= "." remote) merge (str/replace merge #"^refs/heads/" (str "refs/remotes/" remote "/")))))))

(defn commit-oid
  "The OID of the commit that a revision like `HEAD~2`, `v1.0`, `origin/main`, `@{u}`
  or the beginning of an OID means in the Git `repository`, or nil."
  [object-store repository revision]
  (let [refs (into {} (map (juxt :ref identity))
                   (local/read-refs (assoc repository :object-format (local/object-format (local/read-config repository)))))
        [_ base upstream? steps] (re-matches #"(?s)(.*?)(@\{u(?:pstream)?\})?((?:~\d*|\^\d*|\^\{(?:commit)?\})*)" revision)
        oid (cond
              upstream? (upstream repository refs base)
              (contains? #{"" "@"} base) (when (= "@" base) (ref-oid refs "HEAD"))
              :else (or (ref-oid refs base)
                        (when (re-matches #"[0-9a-f]{4,64}" base)
                          (let [commits (reachable/commit-oids object-store
                                                               (filter #(#{:commit :tag} (store/stored-type object-store %))
                                                                       (starting-with object-store base)))]
                            (when (next commits)
                              (throw (ex-info (str "short object ID " base " is ambiguous") {:revision revision :matches commits})))
                            (first commits)))))]
    (reduce (fn [oid [_ kind number]]
              (let [parents (when oid (:parents (reachable/commit object-store oid)))
                    n (if (seq number) (parse-long number) 1)]
                (cond
                  (nil? oid) (reduced nil)
                  (str/starts-with? kind "{") oid
                  (= "~" kind) (nth (iterate #(some->> % (reachable/commit object-store) :parents first) oid) n)
                  (zero? n) oid
                  :else (get (vec parents) (dec n)))))
            (first (reachable/commit-oids object-store (when oid [oid])))
            (map (fn [[all kind number]] [all (if (str/starts-with? all "^{") "{" kind) number])
                 (re-seq #"\^\{(?:commit)?\}|([~^])(\d*)" steps)))))
