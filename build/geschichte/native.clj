(ns geschichte.native
  "AOT preparation for native-image without putting build tooling on the
  resulting image classpath."
  (:require [clojure.java.io :as io]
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
  #{'geschichte.code.cells
    'geschichte.code.embed
    'geschichte.code.markdown
    'geschichte.code.office
    'geschichte.code.pdf
    'geschichte.code.python
    'geschichte.code.tree-sitter
    'geschichte.markdown
    'geschichte.markdown.math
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

(defn -main [& _]
  (clean-directory! "classes")
  (binding [*compile-path* "classes"]
    (doseq [namespace (->> (find-namespaces-in-dir (io/file "src"))
                           distinct
                           (remove optional-namespaces)
                           (concat preloaded-namespaces))]
      (println "Compiling" namespace)
      (compile namespace)))
  (shutdown-agents))
