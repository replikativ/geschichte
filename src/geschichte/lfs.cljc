(ns geschichte.lfs
  "Pointers of Git LFS: small files in the history that stand for large ones kept
  beside it, see `geschichte.lfs.store`.
  https://github.com/git-lfs/git-lfs/blob/main/docs/spec.md"
  (:require [clojure.string :as str]
            [geschichte.bytes :as bytes]))

(def ^:private version "https://git-lfs.github.com/spec/v1")
(def ^:private versions "Git LFS still reads the pointers that it wrote under its first name."
  #{(str "version " version) "version https://hawser.github.com/spec/v1"})

(def max-pointer-bytes "Larger files are no pointers." 1024)

(defn oid? [value]
  (boolean (and (string? value) (re-matches #"[0-9a-f]{64}" value))))

(defn pointer
  "The text of the pointer to the file with the SHA-256 `:oid` and `:size`."
  [{:keys [oid size]}]
  (when-not (and (oid? oid) (int? size) (<= 0 size))
    (throw (ex-info "Not a large file" {:oid oid :size size})))
  (str "version " version "\noid sha256:" oid "\nsize " size "\n"))

(defn parse-pointer
  "The `:oid` and `:size` that the text of a file points to, or nil if it is no
  pointer."
  [text]
  (when (and (<= (count text) max-pointer-bytes) (versions (first (str/split-lines text))))
    (let [{:strs [oid size]} (into {} (map #(let [[k v] (str/split % #" " 2)] [k v])) (str/split-lines text))
          [_ oid] (re-matches #"sha256:([0-9a-f]{64})" (or oid ""))]
      (when (and oid (re-matches #"0|[1-9][0-9]{0,15}" (or size "")))
        {:oid oid :size #?(:clj (parse-long size) :cljs (js/parseInt size 10))}))))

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
