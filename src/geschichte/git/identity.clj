(ns geschichte.git.identity
  "How a native Geschichte commit becomes Git author, committer and parent
  lines. Every exporter must agree here: these lines decide the commit's OID.

  Commits that record a `:geschichte.commit/committer` use `person`. Older
  commits keep `legacy-person`, because a push may have published their OID
  without recording it in the repository."
  (:require [clojure.string :as str]))

(defn well-formed?
  "Whether `value` is already a Git `Name <email>` identity."
  [value]
  (boolean (and (string? value)
                (re-matches #"[^\p{Cntrl}<>]*[^\p{Cntrl}<>\s] <[^\p{Cntrl}<>]*>" value))))

(defn legacy-person
  "Append a placeholder address to `author`, even if it already has one."
  [author]
  (let [name (if (str/blank? author) "unknown" author)
        local (-> name str/lower-case (str/replace #"[^a-z0-9]+" "."))]
    (str name " <" local "@geschichte.invalid>")))

(defn person
  "Git identity for `value`: unchanged when it is `Name <email>`, otherwise the
  name with a placeholder address. Characters Git cannot store are dropped."
  [value]
  (if (well-formed? value)
    value
    (legacy-person (str/trim (str/replace (str value) #"[\p{Cntrl}<>]+" " ")))))

(defn parent-order
  "Parent OIDs with the recorded first parent first and the rest sorted, since
  the native graph stores parents as a set."
  [oids first-oid]
  (into [first-oid] (sort (remove #{first-oid} oids))))
