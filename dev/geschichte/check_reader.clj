(ns geschichte.check-reader
  "Compare what `geschichte.code.read` finds in a project with clj-kondo:

    clojure -M:check-reader ~/project src test

  Run it by hand when the reader changes, on a few projects. Not every
  difference is a mistake of ours: clj-kondo does not see definitions by macros
  that it has no configuration for, nor uses of a type through an import."
  (:require [clj-kondo.core :as kondo]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [geschichte.code.read :as read]))

(def ^:private named-differently
  "Special forms, and what both name differently: `#(f %)` is `fn*` to one."
  (into #{} (map #(str "clojure.core/" %))
        '[if do def quote var let let* loop loop* fn fn* recur throw try catch finally
          new set! . monitor-enter monitor-exit js*]))

(defn- normalized [use]
  (let [use (-> use
                (str/replace #"^cljs\.core/" "clojure.core/")
                (str/replace #"^cljs\.test/" "clojure.test/")
                (str/replace #"(?<=[^./])\.$" ""))]
    (when-not (or (named-differently use) (re-find #"^/?js/" use)) use)))

(defn- our-analysis [files]
  (let [forms (for [file files, form (:forms (read/file file (slurp file)))] (assoc form :file file))
        ns-form? #(= :ns (:kind %))]
    {:lines (update-vals (group-by :file forms) #(mapv :line %))
     :definitions (into #{} (comp (remove ns-form?) (mapcat :defines)) forms)
     :uses (into #{} (for [{:keys [file line uses] :as form} forms, :when (not (ns-form? form))
                           use uses, :let [use (normalized use)], :when use]
                       [file line use]))
     :ns-forms (into #{} (comp (filter ns-form?) (map (juxt :file :line))) forms)}))

(defn- their-analysis [files {:keys [lines ns-forms]}]
  (let [{:keys [var-definitions var-usages]}
        (:analysis (kondo/run! {:lint files :cache false
                                :config {:linters ^:replace {} :analysis true
                                         :output {:canonical-paths false}}}))
        form-line (fn [file row] (last (take-while #(<= % row) (lines file))))]
    {:definitions (into #{} (map (fn [{:keys [ns name]}] (str ns "/" name))) var-definitions)
     :uses (into #{} (for [{:keys [filename row to name defmethod]} var-usages
                           :when (and name row (not defmethod) (not= :clj-kondo/unknown-namespace to))
                           :let [use (normalized (str to "/" name)), line (form-line filename row)]
                           :when (and use (not (ns-forms [filename line])))]
                       [filename line use]))}))

(defn- show [title found]
  (println (str "\n" title ": " (count found)))
  (doseq [[use places] (take 25 (sort-by (juxt (comp - count val) key) (group-by peek found)))]
    (println (format "%6d  %s  %s" (count places) use (str/join ":" (butlast (first (sort places))))))))

(defn -main [root & directories]
  (let [files (->> (or (seq directories) ["src"])
                   (mapcat #(file-seq (io/file root %)))
                   (filter #(.isFile ^java.io.File %))
                   (map str) (filter read/clojure-file?) sort vec)
        ours (our-analysis files)
        theirs (their-analysis files ours)
        both (count (filter (:uses ours) (:uses theirs)))]
    (println (count files) "files. Of clj-kondo's" (count (:uses theirs)) "uses (each once in a form) we find"
             (format "%d, %.2f%%." both (/ (* 100.0 both) (max 1 (count (:uses theirs))))))
    (show "Uses only clj-kondo finds" (remove (:uses ours) (:uses theirs)))
    (show "Uses only we find" (remove (:uses theirs) (:uses ours)))
    (doseq [[title left right] [["Definitions only clj-kondo finds" theirs ours]
                                ["Definitions only we find" ours theirs]]
            :let [found (sort (remove (:definitions right) (:definitions left)))]]
      (println (str "\n" title ": " (count found)))
      (run! #(println "       " %) (take 15 found))))
  (shutdown-agents))
