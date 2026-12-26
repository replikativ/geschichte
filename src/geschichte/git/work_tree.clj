(ns geschichte.git.work-tree
  "The files in a directory that belong to its repository: those that are tracked
  and those that no `.gitignore` excludes. Reads no file but these rules, and
  ignored directories only as far as something in them is tracked."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [geschichte.git.local :as local]
            [geschichte.ignore :as ignore])
  (:import [java.io File]
           [java.nio ByteBuffer]
           [java.nio.file FileVisitResult FileVisitor Files LinkOption NoSuchFileException Path]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util.concurrent TimeUnit]))

(set! *warn-on-reflection* true)

(def ^:private no-links ^"[Ljava.nio.file.LinkOption;" (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private settled-ns
  "Files that changed less than this ago may change once more without another time."
  1000000000)

(defn- stamp
  "What tells whether a file changed without reading it, or nil if that is too
  early to say."
  [now ^BasicFileAttributes attributes]
  (let [changed (.to (.lastModifiedTime attributes) TimeUnit/NANOSECONDS)]
    (when (< settled-ns (- (long now) changed))
      (str (.size attributes) " " changed " " (.fileKey attributes)))))

;; ---------------------------------------------------------------------------
;; What Git tracks

(defn- cstring-end ^long [^bytes payload ^long from]
  (loop [i from] (if (zero? (aget payload i)) i (recur (inc i)))))

(defn- offset-varint
  "The number at `position` as Git writes the offsets in a pack, and what follows."
  [^bytes payload ^long position]
  (loop [position position value 0 first? true]
    (let [byte (bit-and 0xff (aget payload position))
          value (bit-or (bit-shift-left (if first? 0 (inc value)) 7) (bit-and 0x7f byte))]
      (if (zero? (bit-and 0x80 byte))
        [value (inc position)]
        (recur (inc position) value false)))))

(defn- parse-index
  "The paths of the files in a Git index, without links, submodules and the
  directories of a sparse index."
  [^bytes payload object-format]
  (let [buffer (ByteBuffer/wrap payload)
        version (.getInt buffer 4)
        head (+ 40 (long (case object-format :sha1 20 :sha256 32)))]
    (when-not (and (= 0x44495243 (.getInt buffer 0)) (<= 2 version 4))
      (throw (ex-info "Unknown format of the Git index" {:version version})))
    (loop [left (.getInt buffer 8) position 12 previous "" found (transient [])]
      (if (zero? left)
        (persistent! found)
        (let [file? (= 8 (unsigned-bit-shift-right (.getInt buffer (+ position 24)) 12))
              extended? (bit-test (.getShort buffer (+ position head)) 14)
              start (+ position head (if extended? 4 2))
              [path end]
              (if (= 4 version)
                ;; How much to take off the path before, and what to add.
                (let [[cut start] (offset-varint payload start)
                      end (cstring-end payload start)
                      ^bytes before (.getBytes ^String previous "ISO-8859-1")]
                  [(str (String. before 0 (int (- (alength before) (long cut))) "ISO-8859-1")
                        (String. payload (int start) (int (- end (long start))) "ISO-8859-1"))
                   (inc end)])
                (let [end (cstring-end payload start)
                      size (- end position)]
                  [(String. payload (int start) (int (- end start)) "ISO-8859-1")
                   (+ position (* 8 (inc (quot size 8))))]))]
          (recur (dec left) (long end) path
                 (cond-> found
                   file? (conj! (String. (.getBytes ^String path "ISO-8859-1") "UTF-8")))))))))

(defn tracked
  "The paths that the index of a Git repository, as `local/discover` finds it, has."
  [{:keys [git-dir] :as repository}]
  (let [file (io/file git-dir "index")]
    (if (.isFile file)
      (parse-index (Files/readAllBytes (.toPath file)) (local/object-format (local/read-config repository)))
      [])))

;; ---------------------------------------------------------------------------
;; The directory

(defn- rules-in [base ^File file]
  (when (.isFile file) (ignore/parse base (slurp file))))

(defn- home [& names]
  (when-let [home (System/getProperty "user.home")] (apply io/file home names)))

(defn exclusions
  "The rules of a Git repository that are in none of its files: those of the user
  and those in `info/exclude`."
  [{:keys [common-dir] :as repository}]
  (let [configured (or (get (local/read-config repository) "core.excludesfile")
                       (some-> (home ".gitconfig") local/read-config-file (get "core.excludesfile")))
        file (cond
               (nil? configured) (if-let [config (not-empty (System/getenv "XDG_CONFIG_HOME"))]
                                   (io/file config "git" "ignore")
                                   (home ".config" "git" "ignore"))
               (str/starts-with? configured "~/") (home (subs configured 2))
               :else (io/file configured))]
    (into (vec (some->> file (rules-in "")))
          (rules-in "" (io/file common-dir "info" "exclude")))))

(defn files
  "`{path stamp}` of the regular files in the directory `root`, without those that
  are excluded, unless they are `:tracked`. The stamp of a file changes when the
  file does; it is nil when the file changed just now. `:exclusions` are rules that
  come before those in the directory. Repositories inside of it are left out."
  ([root] (files root nil))
  ([root {:keys [exclusions tracked]}]
   (let [^Path top (.toPath (.getCanonicalFile (io/file root)))
         ;; Times of files are those of the clock.
         now (* 1000000 (System/currentTimeMillis))
         path-of (fn [^Path file] (str/replace (str (.relativize top file)) File/separator "/"))
         found (volatile! (transient {}))
         administration? #{".git" ".geschichte"}
         ;; Of the directories that lead to where the walk is, each with the
         ;; function that tells what they exclude.
         rules (volatile! (list [(vec exclusions) (ignore/exclusion exclusions)]))
         excluded? (fn [path directory?]
                     (let [[_ rule-of] (peek @rules) rule (rule-of path directory?)]
                       (and rule (not (:negated? rule)))))]
     (Files/walkFileTree
      top
      (reify FileVisitor
        (preVisitDirectory [_ directory _]
          (let [path (path-of directory) ^Path directory directory
                top? (= top directory)]
            (if (and (not top?)
                     (or (administration? (str (.getFileName directory)))
                         (Files/exists (.resolve directory ".git") no-links)
                         (Files/exists (.resolve directory ".geschichte") no-links)
                         (excluded? path true)))
              FileVisitResult/SKIP_SUBTREE
              (let [[above :as same] (peek @rules)
                    own (rules-in path (.toFile (.resolve directory ".gitignore")))]
                (vswap! rules conj (if (seq own) (let [all (into above own)] [all (ignore/exclusion all)]) same))
                FileVisitResult/CONTINUE))))
        (visitFile [_ file attributes]
          (when (.isRegularFile ^BasicFileAttributes attributes)
            (let [path (path-of file)]
              ;; In a linked work tree `.git` is a file.
              (when-not (or (administration? path) (excluded? path false))
                (vswap! found assoc! path (stamp now attributes)))))
          FileVisitResult/CONTINUE)
        ;; It went away, or is not ours to read.
        (visitFileFailed [_ _ _] FileVisitResult/CONTINUE)
        (postVisitDirectory [_ _ _]
          (vswap! rules pop)
          FileVisitResult/CONTINUE)))
     (let [found (persistent! @found)]
       (reduce (fn [found ^String path]
                 (if-let [^BasicFileAttributes attributes
                          (when-not (contains? found path)
                            (try (Files/readAttributes (.resolve top path) BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" no-links)
                                 (catch NoSuchFileException _ nil)
                                 (catch java.nio.file.FileSystemException _ nil)))]
                   (cond-> found (.isRegularFile attributes) (assoc path (stamp now attributes)))
                   found))
               found tracked)))))
