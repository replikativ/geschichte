(ns geschichte.code.generated
  "Clojure names that no form defines, because a macro does: for `geschichte.code`.

    (emit-api)                             ; from a table that is elsewhere
    (defelements div :div, span :span)     ; from what it is called with

  Macros are not expanded. But that `api/q` is used, that there is a namespace `api`
  and that nothing defines `q` in it is known, and so is which forms there may do
  so. A name that a form contains is taken to be made by that one, any other by all
  that call a macro there.

  What the name depends on is all that such a form uses, itself and through others:
  the macro, its functions, its tables. An exception is what has the same name. When
  the table for `api/q` and `api/pull` lists `query/q`, that is taken for what `api/q`
  is, and is none of the business of `api/pull`. Without this, a change of anything
  that is behind an interface would affect all who use the interface."
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def ^:private plain
  "The kinds of forms that define what they say, or nothing."
  #{:ns :in-ns :require :require-macros :use :use-macros :import :refer-clojure :comment :quote :set! :declare
    :def :defn :defn- :defonce :defmacro :defmulti :defmethod :defprotocol :definterface :defrecord :deftype
    :extend :extend-type :extend-protocol :prefer-method :deftest :use-fixtures :derive :alter-meta! :gen-class
    :println :prn :fdef})

(defn- split [^String name]
  (let [i (.indexOf name "/")]
    (when (< 0 i (dec (.length name))) [(subs name 0 i) (subs name (inc i))])))

(defn- stem "What a constructor makes." [name]
  (or (second (re-matches #"(?:map)?->(.+)" name)) name))

(defn- tokens [text]
  (into #{} (map #(str/replace % #"^:+" "")) (re-seq #"[^\s()\[\]{}\"';#^@~`,]+" text)))

(defn- first-argument [text]
  (second (re-find #"^\(\S+\s+([^\s()\[\]{}\"';#^@~`,]+)" text)))

(defn- makers
  "The forms among `forms`, all of a namespace, that may define `names` with a macro:
  `{form names}`."
  [{:keys [of uses-of text called]} forms names]
  (let [calls-function? (fn [form kind]
                          ;; A function could define something as well, but seldom does.
                          (let [heads (for [used (uses-of form) :when (= (name kind) (second (split used))) head (called used)] (:kind (of head)))]
                            (and (seq heads) (every? #{:defn :defn- :def :defonce :defmulti} heads))))
        candidates (for [form forms
                         :let [{:keys [kind names]} (of form)]
                         :when (and kind (not (plain kind)))
                         :let [text (delay (text form))]]
                     {:form form :names names :function? (calls-function? form kind)
                      :first (delay (first-argument @text)) :tokens (delay (tokens @text))})
        candidates (or (seq (remove :function? candidates)) candidates)
        others (delay (map :form (filter #(empty? (:names %)) candidates)))
        by (fn [test] (seq (map :form (filter test candidates))))]
    (reduce (fn [found [form name]] (update found form (fnil conj #{}) name)) {}
            (for [name names
                  :let [either (hash-set name (stem name))]
                  form (or (by (comp either deref :first)) (by (comp #(some % either) deref :tokens)) @others)]
              [form name]))))

(defn- behind
  "What the `names` that `form` makes in `ns` depend on, in a map with

    :same     of a name those like it elsewhere, `{name #{full}}`
    :forms    what `form` uses, itself and through others, but for these
    :for-same as `:forms`, but without what a table lists that has some of `:same`:
              what else is in there is about the others"
  [{:keys [of uses-of called requires]} ns form names]
  (let [like (fn [used] (let [[other n] (split used)] (when (and n (not= ns other) (names n) (seq (called used))) n)))
        ;; What a table lists besides is about other names. A macro may be one too, such
        ;; as a hook for clj-kondo, but also calls functions, which are next to it.
        followed (fn [form uses]
                   (let [{:keys [kind ns]} (of form)]
                     (cond (and (#{:def :defonce} kind) (some like uses)) nil
                           (< 2 (count (keep like uses))) (filter #(= ns (first (split %))) uses)
                           :else uses)))
        follow (fn [into-tables?]
                 (loop [[next & left] [form] seen #{form} same {}]
                   (if next
                     (let [uses (uses-of next)
                           fresh (into #{} (comp (filter split) (remove like) (mapcat called) (remove seen))
                                       (if into-tables? uses (followed next uses)))]
                       (recur (into (vec left) fresh) (into seen fresh)
                              (reduce (fn [same used] (if-let [n (like used)] (update same n (fnil conj #{}) used) same)) same uses)))
                     {:forms seen :same same})))
        {:keys [same] shallow :forms} (follow false)
        ;; A table may have the names without their namespaces.
        others (disj (into #{} (mapcat requires) (into #{ns} (keep (comp :ns of)) shallow)) ns)
        same (into same (for [n names :when (not (same n))
                              :let [found (into #{} (comp (map #(str % "/" n)) (filter (comp seq called))) others)]
                              :when (seq found)]
                          [n found]))]
    {:same same :for-same shallow :forms (if (every? same names) shallow (:forms (follow true)))}))

(defn generated
  "What is known of the `used` names that no form defines: `:made`, forms with the
  names that they are taken to make, as `{:by form :names :same :for-same :forms}`, see
  `behind`, and `:unknown`, the names for which there is no such form.

    :called     a function of a name that returns the forms that define it
    :namespace? whether a name is that of a namespace here
    :requires   of a namespace, those that it requires
    :forms-in   … and all its forms
    :of         of a form, its `:kind`, `:ns` and `:names`
    :uses-of    … the names it uses
    :text       … and its text"
  [{:keys [used called forms-in namespace?] :as code}]
  (let [missing (reduce (fn [found name]
                          (let [[ns n] (split name)]
                            (cond-> found
                              (and n (namespace? ns) (empty? (called name))) (update ns (fnil conj #{}) n))))
                        {} used)]
    (reduce (fn [found [ns names]]
              (let [made (makers code (forms-in ns) names)
                    full (fn [n] (str ns "/" n))]
                (-> found
                    (update :unknown into (map full) (set/difference names (into #{} (mapcat val) made)))
                    (update :made into (for [[form names] made]
                                         (-> (behind code ns form names)
                                             (assoc :by form :names (into #{} (map full) names))
                                             (update :same update-keys full)))))))
            {:made [] :unknown #{}} missing)))
