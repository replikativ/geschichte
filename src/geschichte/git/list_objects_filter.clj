(ns geschichte.git.list-objects-filter
  "What partial clones leave out, after Git's `list-objects-filter`. All of
  Git's filters are known except `sparse:oid`."
  (:require [clojure.string :as str]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.store :as store])
  (:import [java.net URLDecoder]))

(defn- parse-number
  "Git's numbers may have a unit, as in 10k."
  [text]
  (when-let [[_ digits unit] (re-matches #"(\d{1,12})([kKmMgG]?)" text)]
    (* (parse-long digits)
       (case (str/lower-case unit) "k" 1024 "m" 1048576 "g" 1073741824 1))))

(defn- both [left right]
  (merge-with (fn [a b] (if (set? a) (into #{} (filter a) b) (min a b))) left right))

(defn parse
  "A filter like \"blob:none\" as a map: only blobs smaller than `:blob-limit`,
  only what is less than `:tree-depth` levels below a commit, and only objects
  of the `:types` are sent."
  [spec]
  (let [[_ kind value] (re-matches #"(?s)(blob:limit=|tree:|object:type=|combine:)(.*)" spec)
        number (some-> value parse-number)]
    (cond
      (= "blob:none" spec) {:blob-limit 0}
      (and (= "blob:limit=" kind) number) {:blob-limit number}
      (and (= "tree:" kind) number) {:tree-depth number}
      (and (= "object:type=" kind) (#{"blob" "tree" "commit" "tag"} value)) {:types #{(keyword value)}}
      (= "combine:" kind)
      (transduce (map #(parse (URLDecoder/decode (str/replace % "+" "%2B") "UTF-8")))
                 (completing both) {} (str/split value #"\+"))
      :else (protocol/refuse! (str (if (str/starts-with? spec "sparse:") "filter not supported: '" "invalid filter-spec '")
                                   spec "'")))))

(defn select
  "Those of `oids` that the parsed filter leaves. Its `:tree-depth` has to be
  seen to where the trees are read. Objects in the set `named` always stay."
  [object-store {:keys [blob-limit types]} named oids]
  (if-not (or blob-limit types)
    oids
    (let [stored (store/locate object-store oids)
          wanted? (fn [{:geschichte.git.object/keys [type] :as object}]
                    (and (or (nil? types) (types type))
                         (or (nil? blob-limit) (not= :blob type)
                             (and (pos? (long blob-limit))
                                  (< (long (store/stored-size object-store object)) (long blob-limit))))))]
      (into [] (filter #(or (contains? named %) (wanted? (stored %)))) oids))))
