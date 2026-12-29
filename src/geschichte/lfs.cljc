(ns geschichte.lfs
  "Pointers of Git LFS: small files in the history that stand for large ones kept
  beside it, see `geschichte.lfs.store`.
  https://github.com/git-lfs/git-lfs/blob/main/docs/spec.md"
  (:require [clojure.string :as str]
            [geschichte.bytes :as bytes]))

(def ^:private version "https://git-lfs.github.com/spec/v1")

(def max-pointer-bytes "Larger files are no pointers." 1024)

(defn oid? [value]
  (boolean (and (string? value) (re-matches #"[0-9a-f]{64}" value))))

(defn- size? [value]
  #?(:clj (and (int? value) (<= 0 value))
     :cljs (and (js/Number.isSafeInteger value) (<= 0 value))))

(defn pointer
  "The text of the pointer to the file with the SHA-256 `:oid` and `:size`."
  [{:keys [oid size]}]
  (when-not (and (oid? oid) (size? size))
    (throw (ex-info "Not a large file" {:oid oid :size size})))
  (str "version " version "\noid sha256:" oid "\nsize " size "\n"))

(def ^:private pointer-text
  "Git LFS still reads the pointers that it wrote under its first name, Hawser, and those
  with lines of its extensions."
  (re-pattern (str "version https://(?:git-lfs|hawser)\\.github\\.com/spec/v1\\r?\\n"
                   "(?:ext-[0-9]-\\w+ sha256:[0-9a-f]{64}\\r?\\n)*"
                   "oid sha256:([0-9a-f]{64})\\r?\\n"
                   "size (0|[1-9][0-9]*)(?:\\r?\\n)?")))

(defn parse-pointer
  "The `:oid` and `:size` that the text of a file points to, or nil if it is no
  pointer."
  [text]
  (when (<= (count text) max-pointer-bytes)
    (when-let [[_ oid size] (re-matches pointer-text text)]
      (let [size #?(:clj (parse-long size) :cljs (js/Number size))]
        (when (size? size) {:oid oid :size size})))))

(defn read-pointer
  "`parse-pointer` of the bytes of a file, which may be anything."
  [value]
  (when (<= (bytes/length value) max-pointer-bytes)
    (some-> (try (bytes/decode-utf8-strict value) (catch #?(:clj Exception :cljs :default) _ nil))
            parse-pointer)))

(defn attributes
  "The line in `.gitattributes` with which Git clients that have Git LFS replace the
  pointers at `pattern` by the files. It belongs in the commit of the first of them."
  [pattern]
  (str (-> pattern (str/replace " " "[[:space:]]") (str/replace "#" "\\#")) " filter=lfs diff=lfs merge=lfs -text\n"))
