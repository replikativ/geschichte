(ns geschichte.bench-memory
  "Heap use of whole-repository operations. Run each step in its own JVM with
  the heap limit in question:

     clojure -J-Xmx256m -M:bench-memory DIRECTORY import /path/to/git/repository
     clojure -J-Xmx256m -M:bench-memory DIRECTORY list
     clojure -J-Xmx256m -M:bench-memory DIRECTORY pack [CONCURRENT]

   `import` creates a store in DIRECTORY; `list` finds the objects of a clone
   and `pack` also writes them, as that many concurrent clones over one object
   store. The smallest heap a step completes in is its footprint; time spent
   collecting garbage tells how tight that heap is."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.local :as local]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [com.sun.management ThreadMXBean]
           [java.io OutputStream]
           [java.lang.management GarbageCollectorMXBean ManagementFactory]))

(defn- mib [bytes] (quot (long bytes) 1048576))

(defn- collection-ms []
  (transduce (map #(.getCollectionTime ^GarbageCollectorMXBean %)) +
             (ManagementFactory/getGarbageCollectorMXBeans)))

(defn- clone! [object-store head write?]
  (let [{:keys [oids]} (reachable/missing object-store [head] [])]
    (if write?
      (pack-write/write! object-store oids (OutputStream/nullOutputStream))
      {:objects (count oids)})))

(defn -main [directory step & [argument]]
  (let [config-file (io/file directory "bench.edn")
        threads ^ThreadMXBean (ManagementFactory/getThreadMXBean)
        started (System/nanoTime)
        result
        (if (= "import" step)
          (let [config {:store {:backend :file :path (str (io/file directory "store"))
                                :id (random-uuid)}
                        :schema-flexibility :write :keep-history? true :commit-graph? true}
                head (str/trim (:out (shell/sh "git" "-C" argument "rev-parse" "HEAD")))]
            (d/create-database config)
            (let [conn (d/connect config)]
              (repo/init! conn {:name "bench"})
              (local/import! conn argument {:no-checkout? true})
              (d/release conn))
            (spit config-file (pr-str {:config config :head head}))
            {:head head})
          (let [{:keys [config head]} (read-string (slurp config-file))
                conn (d/connect config)]
            (with-open [object-store (store/open conn)]
              (let [clones (parse-long (or argument "1"))
                    results (mapv deref (doall (repeatedly clones
                                                           #(future (clone! object-store head (= "pack" step))))))]
                (d/release conn)
                (first results)))))]
    (prn (assoc result :step step :ms (quot (- (System/nanoTime) started) 1000000)
                :gc-ms (collection-ms)
                :allocated-mib (mib (.getTotalThreadAllocatedBytes threads))
                :max-heap-mib (mib (.maxMemory (Runtime/getRuntime)))))
    (shutdown-agents)
    (System/exit 0)))
