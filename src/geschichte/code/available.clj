(ns geschichte.code.available
  "The readers for `geschichte.code` that are there: always that of Clojure, and
  those of lesart for which there are the libraries (`geschichte.code.lesart`)."
  (:require [geschichte.code :as code]))

(defn- optional
  "What `symbol` names, or nil where its libraries are missing."
  [symbol]
  (try (requiring-resolve symbol)
       (catch java.io.FileNotFoundException _ nil)
       ;; A class that one of its namespaces imports.
       (catch clojure.lang.Compiler$CompilerException _ nil)
       (catch ClassNotFoundException _ nil)))

(def ^:private lesart
  "The readers of lesart, as a function, and the formats that it can read."
  (delay (when-let [readers (optional 'geschichte.code.lesart/readers)]
           [readers (cond-> [:python :typescript :java :go :rust :office]
                      (optional 'lesart.markdown/reader) (conj :markdown)
                      (optional 'lesart.pdf/reader) (conj :pdf))])))

(defn readers
  "All readers that are there, set up for a branch. Takes `:ref` and
  `:object-store`, as `geschichte.code/index!` does."
  ([conn] (readers conn nil))
  ([conn opts]
   (if-let [[of-lesart formats] @lesart]
     (into [code/clojure] (of-lesart conn (assoc opts :formats formats)))
     [code/clojure])))

(defn index!
  "`geschichte.code/index!` with all of them. Reads what the repository says about
  the names in its files only if there is something new."
  ([conn] (index! conn nil))
  ([conn opts]
   (let [without-settings (into [code/clojure]
                                (when-let [[_ formats] @lesart] ((optional 'lesart.core/readers) {:formats formats})))
         plain (assoc opts :readers without-settings)]
     (code/index! conn (if (code/current? conn plain) plain (assoc opts :readers (readers conn opts)))))))
