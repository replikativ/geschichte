(ns geschichte.bench-objects
  "Object-read benchmark against a real repository:

     clojure -M:bench-objects /path/to/git/repository

   Imports the repository's packs into a temporary file store, then reads every
   object reachable from HEAD, which is the work a Git server does for a clone.
   Native `git rev-list` over the same history is printed for scale; it lists
   objects without reading blob contents."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.local :as local]
            [geschichte.git.object :as object]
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
      {:objects (count seen) :bytes bytes})))

(defn- git [source & args]
  (let [{:keys [exit out err]} (apply shell/sh "git" "-C" source args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    out))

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
                  [_ git-ms] (timed #(git source "rev-list" "--objects" head))]
              (prn (merge (ffirst walks)
                          {:import-ms import-ms
                           :walk-ms (mapv second walks)
                           :native-rev-list-ms git-ms})))))
        (d/release conn))
      (finally (delete-tree! directory)))
    (shutdown-agents)))
