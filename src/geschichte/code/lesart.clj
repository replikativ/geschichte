(ns geschichte.code.lesart
  "Other files than Clojure ones for `geschichte.code`: the readers of lesart, set
  up by what the repository says. See `lesart.core` for the forms and their names.

  Optional. Requires `org.replikativ/lesart` (the `:lesart` alias)."
  (:require [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.object :as object]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]
            [lesart.core :as lesart]))

(defn- files-in
  "`{path oid}` of the files in a tree, without links and submodules."
  [object-store tree]
  (loop [[[prefix tree] & left] [["" tree]] found {}]
    (if-not tree
      found
      (let [entries (object/parse-tree (store/read-payload object-store tree))
            of-mode (fn [modes] (for [{:keys [mode name oid]} entries :when (modes mode)] [(str prefix name) oid]))]
        (recur (into (vec left) (map (fn [[path oid]] [(str path "/") oid])) (of-mode #{"40000"}))
               (into found (of-mode #{"100644" "100755" "100664"})))))))

(defn settings
  "What the latest commit of a branch says about the names of its files, in go.mod,
  Cargo.toml, tsconfig.json and so on: see `lesart.core/settings`. Takes `:ref` and
  `:object-store`, as `geschichte.code/index!` does."
  ([conn] (settings conn nil))
  ([conn {:keys [ref object-store]}]
   (let [ref (or ref (repo/current-ref conn))]
     (store/with-store
       (or object-store conn)
       (fn [object-store]
         (let [target (get-in (ls-refs/served-refs object-store #{ref}) [ref :oid])
               tip (first (reachable/commit-oids object-store (when target [target])))
               files (if tip (files-in object-store (:tree (reachable/commit object-store tip))) {})]
           (lesart/settings (keys files) #(String. ^bytes (store/read-payload object-store (files %)) "UTF-8"))))))))

(defn readers-of
  "The readers of the `:formats` for files that are in no commit: `paths` are all of
  them and `read` returns the bytes of one, nil if it is gone."
  [paths read {:keys [formats]}]
  (lesart/readers (assoc (dissoc (lesart/settings paths (fn [path] (let [^bytes payload (or (read path) (byte-array 0))] (String. payload "UTF-8")))) :unreadable)
                         :formats formats)))

(defn readers
  "The readers of the `:formats`, those of `lesart.core/source` if not given, with
  the `settings` of a branch:

    (code/index! conn {:readers (into [code/clojure] (files/readers conn))})

  For documents, `{:formats (into lesart.core/source [:markdown :office])}`.
  Takes `:settings` to correct these, merged by format, and what `settings` does.
  Files that are in the index are not read again when the settings change."
  ([conn] (readers conn nil))
  ([conn {:keys [formats] given :settings :as opts}]
   (lesart/readers (assoc (merge-with merge (dissoc (settings conn opts) :unreadable) given) :formats formats))))
