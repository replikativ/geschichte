(ns geschichte.native
  "AOT preparation for native-image without putting build tooling on the
  resulting image classpath."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.namespace.find :refer [find-namespaces-in-dir]]))

(defn- clean-directory! [directory]
  (let [directory (io/file directory)]
    (when (.exists directory)
      (doseq [file (->> (file-seq directory) rest (sort-by #(.length (.getPath %)) >))]
        (io/delete-file file true)))
    (.mkdirs directory)))

(def ^:private optional-namespaces
  "Integrations that are not part of the standalone native CLI. Most require
   dependencies supplied by their own aliases."
  #{'geschichte.code.embed
    'geschichte.yggdrasil})

(def ^:private preloaded-namespaces
  "Dependencies of the CLI that `tools.namespace` has already loaded here, in
   dependency order. `compile` writes no classes for loaded dependencies, so
   they are compiled by name."
  '[clojure.tools.reader.impl.utils
    clojure.tools.reader.reader-types
    clojure.tools.reader.impl.inspect
    clojure.tools.reader.impl.errors
    clojure.tools.reader.impl.commons
    clojure.tools.reader.default-data-readers
    clojure.tools.reader])

(defn- check-reflection!
  "Fail if something of ours is called by reflection: it has no methods for that
  in a native image, and would only fail there, when it is used."
  [warnings]
  (when-let [ours (seq (filter #(re-find #"^Reflection warning, (geschichte|lesart)/" %) (str/split-lines warnings)))]
    (throw (ex-info (str/join "\n" (cons "Add type hints for the native image:" (distinct ours))) {}))))

(defn -main [& _]
  (clean-directory! "classes")
  (let [warnings (java.io.StringWriter.)]
    (binding [*compile-path* "classes"
              *warn-on-reflection* true
              *err* warnings]
      (doseq [namespace (concat preloaded-namespaces
                                (->> (find-namespaces-in-dir (io/file "src"))
                                     distinct
                                     (remove optional-namespaces))
                                ['geschichte.native-cli])]
        (println "Compiling" namespace)
        (compile namespace)))
    (check-reflection! (str warnings)))
  (shutdown-agents))
