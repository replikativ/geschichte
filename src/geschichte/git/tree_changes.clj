(ns geschichte.git.tree-changes
  "Which files differ between two stored Git trees. Only the directories that
  differ are read."
  (:require [geschichte.git.object :as object]
            [geschichte.git.store :as store]))

(set! *warn-on-reflection* true)

(defn- entries [object-store tree]
  (if tree
    (into {} (map (juxt :name identity))
          (object/parse-tree (store/read-payload object-store tree)))
    {}))

(defn- side [entry directory?]
  (when (and entry (= directory? (= "40000" (:mode entry))))
    entry))

(defn changes
  "`{path [old new]}` of the files that differ between the trees with the ids
  `old` and `new`, either of which may be nil. The files are entries with a
  `:mode` and an `:oid`, or nil where there is none.

  `:file?` selects paths. `:directory?` is asked about a directory, by its path,
  before it is read; by default all are read."
  ([object-store old new] (changes object-store old new nil))
  ([object-store old new {:keys [file? directory?]
                          :or {file? (constantly true) directory? (constantly true)}}]
   (letfn [(walk [found old new prefix]
             (if (= old new)
               found
               (let [before (entries object-store old)
                     after (entries object-store new)]
                 (reduce
                  (fn [found name]
                    (let [old (before name)
                          new (after name)
                          path (str prefix name)
                          same? (and (= (:oid old) (:oid new)) (= (:mode old) (:mode new)))
                          old-directory (:oid (side old true))
                          new-directory (:oid (side new true))
                          old-file (side old false)
                          new-file (side new false)]
                      (cond-> found
                        (and (not same?) (or old-directory new-directory) (directory? path))
                        (walk old-directory new-directory (str path "/"))
                        (and (not same?) (or old-file new-file) (file? path))
                        (assoc path [old-file new-file]))))
                  found (into (set (keys before)) (keys after))))))]
     (walk {} old new ""))))
