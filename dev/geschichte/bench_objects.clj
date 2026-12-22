(ns geschichte.bench-objects
  "Object-read benchmark against a real repository:

     clojure -M:bench-objects /path/to/git/repository

   Imports the repository's packs into a temporary file store. Reads every
   object reachable from HEAD, then does the work of a Git server for a clone:
   list those objects, which needs only commits and trees, and write them as one
   pack. Native Git checks the last pack.
   Native `git rev-list` over the same history is printed for scale; it lists
   objects without reading blob contents."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.local :as local]
            [geschichte.git.object :as object]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- timed [f]
  (let [start (System/nanoTime)
        value (f)]
    [value (/ (- (System/nanoTime) start) 1e6)]))

(defn- children [{:geschichte.git.object/keys [type] :keys [payload]}]
  (case type
    :commit (let [{:keys [tree parents]} (object/parse-commit payload)]
              (cons tree parents))
    ;; Gitlinks name commits of another repository.
    :tree (into [] (comp (remove #(= "160000" (:mode %))) (map :oid))
                (object/parse-tree :sha1 payload))
    nil))

(defn- walk [object-store head]
  (loop [pending [head] seen #{head} bytes 0]
    (if-let [oid (peek pending)]
      (let [object (store/read-object object-store oid)
            unseen (into [] (comp (remove seen) (distinct)) (children object))]
        (recur (into (pop pending) unseen) (into seen unseen)
               (+ bytes (alength ^bytes (:payload object)))))
      {:oids seen :bytes bytes})))

(defn- git [source & args]
  (let [{:keys [exit out err]} (apply shell/sh "git" "-C" source args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    out))

(defn- list-objects [object-store head]
  (loop [pending [head] seen (transient #{head})]
    (if-let [oid (peek pending)]
      (let [{:geschichte.git.object/keys [type] :keys [payload]}
            (store/read-object object-store oid)
            entries (if (= :tree type)
                      (remove #(= "160000" (:mode %)) (object/parse-tree :sha1 payload))
                      (map #(hash-map :oid %)
                           (let [{:keys [tree parents]} (object/parse-commit payload)]
                             (cons tree parents))))
            [pending seen]
            (reduce (fn [[pending seen :as state] {:keys [oid mode]}]
                      (cond
                        (contains? seen oid) state
                        (or (nil? mode) (= "40000" mode)) [(conj pending oid) (conj! seen oid)]
                        :else [pending (conj! seen oid)]))
                    [(pop pending) seen] entries)]
        (recur pending seen))
      (persistent! seen))))

(defn- write-pack! [object-store oids file]
  (with-open [out (io/output-stream file)]
    (pack-write/write! object-store oids out)))

(defn- verify-pack! [directory file]
  (let [target (str (io/file directory "check.git"))]
    (git "." "init" "-q" "--bare" target)
    (let [{:keys [exit err]} (shell/sh "git" "-C" target "index-pack" "--strict"
                                       "--stdin" :in file)]
      (when-not (zero? exit) (throw (ex-info err {:file file}))))))

(defn- delete-tree! [file]
  (run! io/delete-file (reverse (file-seq file))))

(defn -main [& [source]]
  (when-not source
    (println "usage: clojure -M:bench-objects /path/to/git/repository")
    (System/exit 2))
  (let [head (str/trim (git source "rev-parse" "HEAD"))
        directory (.toFile (Files/createTempDirectory
                            "geschichte-bench-objects" (make-array FileAttribute 0)))
        config {:store {:backend :file :path (str (io/file directory "store"))
                        :id (random-uuid)}
                :schema-flexibility :write :keep-history? true
                :commit-graph? true}]
    (try
      (d/create-database config)
      (let [conn (d/connect config)]
        (repo/init! conn {:name "bench"})
        (let [[_ import-ms] (timed #(local/import! conn source {:no-checkout? true}))]
          (with-open [object-store (store/open conn)]
            (let [walks (vec (repeatedly 3 #(timed (fn [] (walk object-store head)))))
                  {:keys [oids bytes]} (ffirst walks)
                  lists (vec (repeatedly 3 #(timed (fn [] (list-objects object-store head)))))
                  file (io/file directory "clone.pack")
                  packs (vec (repeatedly 3 #(timed (fn [] (write-pack! object-store oids file)))))
                  [_ git-ms] (timed #(git source "rev-list" "--objects" head))]
              (assert (= oids (ffirst lists)))
              (verify-pack! directory file)
              (prn {:object-bytes bytes
                    :import-ms import-ms
                    :walk-ms (mapv second walks)
                    :list-ms (mapv second lists)
                    :pack (ffirst packs)
                    :pack-ms (mapv second packs)
                    :native-rev-list-ms git-ms}))))
        (d/release conn))
      (finally (delete-tree! directory)))
    (shutdown-agents)))
