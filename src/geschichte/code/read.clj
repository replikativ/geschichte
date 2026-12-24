(ns geschichte.code.read
  "Reads Clojure source without loading it: the top-level forms of a file, what
  each of them defines, and which vars and keywords it refers to.

  A file is first cut into forms by its brackets alone, so that a form the
  reader rejects costs only itself. Each form is then read once per platform
  its file is for (`.cljc` files for `:clj` and `:cljs`), and its symbols are
  resolved with the aliases and refers of the file's `ns` form, leaving out
  local names. Macros are not expanded: the names bound by an unknown macro are
  guessed from its name and shape."
  (:require [clojure.string :as str]
            [clojure.tools.reader :as r]
            [clojure.tools.reader.reader-types :as rt]))

;; ---------------------------------------------------------------------------
;; Cutting a file into forms

(defn- fail! [message position]
  (throw (ex-info message {:type ::syntax :position position})))

(defn- blank-char? [c]
  (or (= \, c) (Character/isWhitespace (char c))))

(defn- token-end ^long [^String s ^long start]
  (let [limit (.length s)]
    (loop [i start]
      (if (or (>= i limit)
              (let [c (.charAt s i)]
                (or (blank-char? c) (not (neg? (.indexOf "\";@^`~()[]{}\\" (int c)))))))
        i
        (recur (inc i))))))

(defn- line-end ^long [^String s ^long start]
  (let [end (.indexOf s "\n" start)]
    (if (neg? end) (.length s) end)))

(defn- string-end ^long [^String s ^long quote-at]
  (let [limit (.length s)]
    (loop [i (inc quote-at)]
      (if (>= i limit)
        (fail! "Unclosed string" quote-at)
        (case (.charAt s i)
          \\ (recur (+ i 2))
          \" (inc i)
          (recur (inc i)))))))

(declare form-end)

(defn- next-start
  "Where the next form, closing bracket or the end is: after whitespace,
  comments and discarded forms."
  ^long [^String s ^long start]
  (let [limit (.length s)]
    (loop [i start]
      (if (>= i limit)
        limit
        (let [c (.charAt s i)
              following (when (< (inc i) limit) (.charAt s (inc i)))]
          (cond
            (blank-char? c) (recur (inc i))
            (= \; c) (recur (line-end s i))
            (and (= \# c) (= \! following)) (recur (line-end s i))
            (and (= \# c) (= \_ following)) (recur (long (form-end s (+ i 2))))
            :else i))))))

(defn- collection-end ^long [^String s ^long open-at]
  (let [closing (case (.charAt s open-at) \( \) \[ \] \{ \})]
    (loop [i (next-start s (inc open-at))]
      (when (>= i (.length s)) (fail! "Unclosed bracket" open-at))
      (if (= closing (.charAt s i))
        (inc i)
        (recur (next-start s (long (form-end s i))))))))

(defn- form-end
  "The end of the form that starts at or after `start`."
  [^String s ^long start]
  (let [i (next-start s start)
        limit (.length s)
        at (fn [^long i] (when (< i limit) (.charAt s i)))
        two-forms #(form-end s (long (form-end s (long %))))]
    (when (>= i limit) (fail! "A form is missing" start))
    (case (.charAt s i)
      (\( \[ \{) (collection-end s i)
      (\) \] \}) (fail! "Unmatched closing bracket" i)
      \" (string-end s i)
      \\ (token-end s (min limit (+ i 2)))
      (\' \` \@) (form-end s (inc i))
      \~ (form-end s (if (= \@ (at (inc i))) (+ i 2) (inc i)))
      \^ (two-forms (inc i))
      \# (case (at (inc i))
           \" (string-end s (inc i))
           (\( \{) (collection-end s (inc i))
           (\' \=) (form-end s (+ i 2))
           \^ (two-forms (+ i 2))
           \? (form-end s (if (= \@ (at (+ i 2))) (+ i 3) (+ i 2)))
           \# (token-end s (+ i 2))
           \: (form-end s (token-end s (+ i 2)))
           (nil \<) (fail! "Unreadable form" i)
           (form-end s (token-end s (inc i))))
      ;; A token has at least one character, so that this always advances.
      (max (inc i) (token-end s i)))))

(defn- normalize [text]
  (-> ^String text
      (str/replace #"^\uFEFF" "")
      (str/replace #"\r\n?" "\n")))

(defn slices
  "The top-level forms of `text` as `{:text :line}`, exactly as written, without
  the comments between them. Where the brackets do not match, the forms before
  come with an `:error` in the metadata of the result."
  [text]
  (let [^String s (normalize text)
        limit (.length s)]
    (loop [from 0 line (long 1) found []]
      (let [[start end error]
            (try
              (let [start (next-start s from)]
                [start (when (< start limit) (form-end s start))])
              (catch clojure.lang.ExceptionInfo e [nil nil (ex-message e)])
              (catch StackOverflowError _ [nil nil "Nested too deeply"]))]
        (cond
          error (with-meta found {:error error})
          (nil? end) found
          :else
          (let [lines (fn [^long from ^long to]
                        (loop [i from n 0]
                          (if (< i to)
                            (recur (inc i) (if (= \newline (.charAt s i)) (inc n) n))
                            n)))
                line (+ line (long (lines from start)))]
            (recur (long end) (+ line (long (lines start end)))
                   (conj found {:text (subs s start end) :line line}))))))))

;; ---------------------------------------------------------------------------
;; Reading a form

(def ^:private unqualified
  "Stands for the namespace being read: `::name` and the plain symbols in a
  syntax quote come out of the reader in this one."
  (create-ns 'geschichte.code.unqualified))

(def ^:private unqualified-name (name (ns-name unqualified)))

(defn read-form
  "Read the first form in `text` for `platform` without evaluating anything, or
  nil when it has none. `aliases` maps alias symbols to namespace names; an
  unknown alias stands for itself, and tagged literals for their value."
  ([text] (read-form text :clj nil))
  ([text platform aliases]
   (binding [*ns* unqualified
             r/*read-eval* false
             r/*alias-map* (fn [alias] (symbol (or (get aliases alias) alias)))
             r/*default-data-reader-fn* (fn [_ value] value)
             r/*data-readers* {'inst identity 'uuid identity}]
     (r/read {:eof nil :read-cond :allow :features (if (= :bb platform) #{:bb :clj} #{platform})}
             (rt/string-push-back-reader text)))))

;; ---------------------------------------------------------------------------
;; The namespace a file sets up

(def ^:private core-names
  (into #{} (map name) (keys (ns-publics 'clojure.core))))

(def ^:private test-names
  "What `clojure.test` gives those who refer all of it."
  #{"deftest" "deftest-" "is" "are" "testing" "use-fixtures" "run-tests" "run-all-tests"
    "do-report" "report" "function?" "with-test" "join-fixtures" "compose-fixtures"
    "test-var" "test-vars" "test-ns" "successful?" "async"})

(defn- as-map [options] (apply hash-map (cond-> options (odd? (count options)) butlast)))

(defn- add-lib [context lib options {:keys [use? prefix]}]
  (if (string? lib)
    ;; A JavaScript module: known, but not a namespace.
    (cond-> context (:as options) (assoc-in [:aliases (:as options)] "js"))
    (let [ns-name (str (when prefix (str prefix ".")) lib)
          {:keys [as as-alias refer refer-macros only rename]} options
          listed #(when (sequential? %) %)
          names (concat (listed refer) (listed refer-macros) (listed only))
          refer-to (fn [context local original]
                     (assoc-in context [:refers (name local)] (str ns-name "/" (name original))))]
      (as-> context context
        (cond-> context (not as-alias) (update :requires conj ns-name))
        (reduce (fn [context alias] (assoc-in context [:aliases alias] ns-name))
                context (filter symbol? [as as-alias]))
        (reduce #(refer-to %1 %2 %2) context (filter symbol? names))
        (reduce (fn [context [original local]] (refer-to context local original))
                context (when (map? rename) rename))
        (cond-> context
          (or (= :all refer) (and use? (not (contains? options :only))))
          (update :refer-all conj ns-name))))))

(defn- add-spec [context spec {:keys [prefix] :as mode}]
  (cond
    (or (symbol? spec) (string? spec)) (add-lib context spec nil mode)
    (and (sequential? spec) (seq spec))
    (let [[lib & more] spec]
      (if (or (empty? more) (keyword? (first more)))
        (add-lib context lib (as-map more) mode)
        (reduce #(add-spec %1 %2 (assoc mode :prefix (str (when prefix (str prefix ".")) lib)))
                context more)))
    :else context))

(defn- package-ns "The namespace that has its classes in `package`." [package]
  (str/replace package "_" "-"))

(defn- add-import
  "Classes come from packages, but those of `deftype`, `defrecord` and
  `defprotocol` from what is a namespace as well."
  [context spec]
  (let [spec (if (and (seq? spec) (= 'quote (first spec))) (second spec) spec)
        [package & classes] (if (symbol? spec)
                              (let [n (name spec) dot (.lastIndexOf n ".")]
                                (when (pos? dot) [(subs n 0 dot) (subs n (inc dot))]))
                              (when (sequential? spec) spec))]
    (if (or (symbol? package) (string? package))
      (reduce #(assoc-in %1 [:imports (name %2)] (package-ns (name package))) context
              (filter #(or (symbol? %) (string? %)) classes))
      context)))

(defn- add-clause [context [kind & specs]]
  (case (when (keyword? kind) (name kind))
    ("require" "require-macros") (reduce #(add-spec %1 %2 nil) context specs)
    ("use" "use-macros") (reduce #(add-spec %1 %2 {:use? true}) context specs)
    "import" (reduce add-import context specs)
    "refer-clojure"
    (let [{:keys [exclude only rename]} (as-map specs)]
      (cond-> (update context :excluded into (map name) (concat exclude (keys rename)))
        only (assoc :only (into #{} (map name) only))
        rename (update :refers into (map (fn [[original local]]
                                           [(name local) (str "clojure.core/" original)]))
                       rename)))
    context))

(def ^:private no-context
  {:ns nil :aliases {} :refers {} :imports {} :refer-all #{} :excluded #{} :requires #{}})

(defn- enter
  "The context after the top-level `form`."
  [context form]
  (if-not (and (seq? form) (symbol? (first form)))
    context
    (let [[head & [target :as args]] form
          unquoted #(if (and (seq? %) (= 'quote (first %))) (second %) %)]
      (case (name head)
        "ns" (if (symbol? target)
               (reduce add-clause (assoc no-context :ns (name target)) (filter seq? args))
               context)
        "in-ns" (if-let [target (as-> (unquoted target) target (when (symbol? target) target))]
                  (assoc context :ns (name target))
                  context)
        ("require" "use" "import" "refer-clojure")
        (add-clause context (cons (keyword (name head)) (map unquoted args)))
        context))))

;; ---------------------------------------------------------------------------
;; Definitions

(defn- head-name [form]
  (when (and (seq? form) (symbol? (first form))) (name (first form))))

(defn- defining? [head]
  (and head (str/starts-with? head "def") (not (str/starts-with? head "default"))
       (not (#{"defmethod" "deflate"} head))))

(def ^:private definers
  "What defines something also inside of a macro that is not known."
  #{"def" "defn" "defn-" "defonce" "defmacro" "defmulti" "defprotocol" "defrecord" "deftype"
    "deftest"})

(defn- defined
  "The names `form` defines, without its namespace."
  [form]
  (let [head (head-name form)
        target (when (seq? form) (second form))]
    (cond
      (#{"do" "let" "when" "when-not" "if" "if-not"} head) (mapcat defined (rest form))
      (and (defining? head) (symbol? target))
      (let [n (name target)]
        (concat
         [n]
         (case head
           "defrecord" [(str "->" n) (str "map->" n)]
           "deftype" [(str "->" n)]
           ("defprotocol" "definterface" "defprotocol+")
           (keep head-name (drop 2 form))
           nil)))
      (and head (not (defining? head)) (not (#{"comment" "quote" "defmethod" "ns"} head)))
      (mapcat #(when (definers (head-name %)) (defined %)) (rest form)))))

(defn- declared [form]
  (if (= "declare" (head-name form))
    (map name (filter symbol? (rest form)))
    (defined form)))

;; ---------------------------------------------------------------------------
;; References

(defn- resolve-class
  "The `namespace/Name` of a type or protocol imported as the class `n` or
  written out like one. A package is taken for a namespace if the file requires
  it, which it does to have the class at all."
  [{:keys [ns imports requires]} ^String n]
  (let [dot (.lastIndexOf n ".")
        [package n] (if (pos? dot)
                      [(package-ns (subs n 0 dot)) (subs n (inc dot))]
                      [(get imports n) n])]
    (when (and package (or (= ns package) (contains? requires package)))
      (str package "/" n))))

(defn- resolve-name
  "The `namespace/name` that `symbol` refers to, or nil for names that are
  unknown or (as in Java interop) not Clojure's."
  [{:keys [ns aliases refers refer-all excluded only own] :as context} symbol]
  (let [n (name symbol)
        ;; `(Name. 1)` makes one.
        n (if (re-find #"[^.]\.$" n) (subs n 0 (dec (count n))) n)
        qualifier (namespace symbol)
        qualifier (when-not (= unqualified-name qualifier) qualifier)]
    (if qualifier
      (let [target (get aliases (clojure.core/symbol qualifier) qualifier)
            target (if (= "cljs.core" target) "clojure.core" target)]
        ;; `Math/abs` and `java.util.UUID/randomUUID` name classes.
        (when-not (or (= "js" target) (= "" target) (str/ends-with? target ".")
                      (Character/isUpperCase
                       (.charAt ^String target (inc (.lastIndexOf ^String target ".")))))
          (str target "/" n)))
      (cond
        (contains? own n) (str ns "/" n)
        (contains? refers n) (refers n)
        (and (contains? core-names n) (not (contains? excluded n))
             (or (nil? only) (contains? only n)))
        (str "clojure.core/" n)
        (and (contains? refer-all "clojure.test") (contains? test-names n))
        (str "clojure.test/" n)
        :else
        (or (resolve-class context n)
            ;; Of several namespaces referred to as a whole, it could be any.
            (when (and (re-matches #"[^A-Z.&%][^.]*" n) (not (special-symbol? symbol))
                       (not (str/includes? n "__")))
              (let [candidates (disj refer-all "clojure.test")]
                (when (= 1 (count candidates)) (str (first candidates) "/" n)))))))))

(def ^:private syntax-quote-functions
  "What the reader turns a syntax quote into calls of, written out in full."
  '#{clojure.core/sequence clojure.core/seq clojure.core/concat clojure.core/list
     clojure.core/apply clojure.core/vector clojure.core/hash-map clojure.core/hash-set
     clojure.core/with-meta})

(def ^:private let-like
  #"(let|loop|for|for-all|doseq|dotimes|with-open|(if|when)-(let|some)|with-local-vars|.*-(let|loop|for|doseq))\*?|plet|dofor")

(defn- parameters? [form]
  (and (vector? form) (every? #(or (symbol? %) (map? %) (vector? %) (= :as %)) form)))

(defn- references
  "The vars and qualified keywords `form` refers to, as `{:uses :keywords}`."
  [{:keys [ns] :as context} form]
  (let [uses (volatile! (transient #{}))
        keywords (volatile! (transient #{}))]
    (letfn
     [(use! [symbol]
        (when-let [found (resolve-name context symbol)] (vswap! uses conj! found)))
      ;; The type hint of a form
      (tag! [form]
        (when-let [tag (:tag (meta form))]
          (when (and (symbol? tag) (re-find #"^([^.]+\.)*[A-Z][^.]*$" (name tag)))
            (use! tag))))
      (keyword! [k]
        (when-let [qualifier (namespace k)]
          (vswap! keywords conj!
                  (if (= unqualified-name qualifier) (keyword ns (name k)) k))))
      (walk-all [locals forms] (run! #(walk locals %) forms))
      (walk-map [walk-value m]
        (doseq [[k v] m]
          ;; {:person/keys [name]} reads :person/name.
          (if (and (keyword? k) (namespace k) (#{"keys" "syms"} (name k)) (vector? v))
            (when (= "keys" (name k))
              (run! #(keyword! (keyword (namespace k) (name %))) (filter ident? v)))
            (do (walk-value k) (walk-value v)))))
      (walk-data [form]
        (cond
          (symbol? form) (when (namespace form) (use! form))
          (keyword? form) (keyword! form)
          (map? form) (walk-map walk-data form)
          (coll? form) (run! walk-data form)))
      ;; Returns `locals` with the names that `pattern` binds.
      (bind [locals pattern]
        (tag! pattern)
        (cond
          (symbol? pattern) (conj locals (name pattern))
          (vector? pattern) (reduce bind locals (remove keyword? pattern))
          (map? pattern)
          (let [bound (reduce
                       (fn [locals [k v]]
                         (cond
                           (and (keyword? k) (#{"keys" "syms" "strs"} (name k)))
                           (into locals (map name) (filter ident? v))
                           (= :as k) (bind locals v)
                           (keyword? k) locals
                           :else (bind locals k)))
                       locals pattern)]
            (doseq [[k v] pattern]
              (cond
                (= :or k) (when (map? v) (walk-all bound (vals v)))
                (and (keyword? k) (= "keys" (name k)))
                (do (walk-map (constantly nil) {k v})
                    (run! keyword! (filter keyword? v)))
                (keyword? k) nil
                :else (walk locals v)))
            bound)
          :else locals))
      (walk-bindings [locals bindings]
        (reduce (fn [locals [pattern value]]
                  (cond
                    (and (= :let pattern) (vector? value)) (walk-bindings locals value)
                    (keyword? pattern) (do (walk locals value) locals)
                    :else (do (walk locals value) (bind locals pattern))))
                locals (partition-all 2 bindings)))
      ;; What follows the name in `defn`, `fn` and the like.
      (walk-function [locals tail]
        (let [[before [parameters & body]] (split-with (complement parameters?) tail)
              arity? #(and (seq? %) (parameters? (first %)))]
          (if (some arity? before)
            (doseq [part tail]
              (if (arity? part) (walk-function locals part) (walk locals part)))
            (do (walk-all locals before)
                (walk-all (bind locals parameters) body)))))
      ;; What follows the fields in `deftype`, `reify` and the like.
      (walk-methods [locals tail]
        (doseq [part tail]
          (if (and (seq? part) (symbol? (first part)))
            (walk-function locals (rest part))
            (walk locals part))))
      ;; A step of `->` has its first argument from the step before.
      (walk-step [locals step]
        (walk locals (if (and (seq? step) (symbol? (first step)))
                       (list* (first step) nil (rest step))
                       step)))
      ;; The metadata of the name that a form defines.
      (walk-metadata [locals name]
        (tag! name)
        (some->> (dissoc (meta name) :tag :line :column :end-line :end-column :file :source)
                 (walk locals)))
      (walk-call [locals [head & args :as form]]
        (let [n (name head)
              local? (and (nil? (namespace head)) (contains? locals n))
              [target & more] args]
          (when-not (or local? (syntax-quote-functions head)) (use! head))
          (cond
            local? (walk-all locals args)
            (#{"->" "some->" "doto"} n)
            (do (walk locals target) (run! #(walk-step locals %) more))
            (= "cond->" n)
            (do (walk locals target)
                (doseq [[test step] (partition-all 2 more)]
                  (walk locals test)
                  (walk-step locals step)))
            (= "quote" n) (walk-data target)
            (= "var" n) (when (symbol? target) (use! target))
            (#{"fn" "fn*"} n)
            (if (symbol? target)
              (walk-function (bind locals target) more)
              (walk-function locals args))
            (and (vector? target) (re-matches let-like n))
            (walk-all (walk-bindings locals target) more)
            (#{"letfn" "letfn*"} n)
            (let [specs (when (vector? target) (filter seq? target))
                  locals (reduce bind locals (map first specs))]
              (run! #(walk-function locals (rest %)) specs)
              (walk-all locals more))
            (= "as->" n)
            (do (walk locals target) (walk-all (bind locals (first more)) (rest more)))
            (= "catch" n) (walk-all (bind locals (first more)) (rest more))
            (= "case" n)
            (do (walk locals target)
                (doseq [[test result :as clause] (partition-all 2 more)]
                  (if (next clause)
                    (do (walk-data test) (walk locals result))
                    (walk locals test))))
            (= "." n)
            (do (walk locals target)
                (walk-all locals (if (seq? (first more)) (rest (first more)) (rest more))))
            (= "ns" n) nil
            (= "declare" n) nil
            (#{"defprotocol" "definterface"} n) nil
            (= "reify" n) (walk-methods locals args)
            (= "proxy" n) (do (walk locals (first more)) (walk-methods locals (rest more)))
            (#{"extend-type" "extend-protocol"} n) (walk-methods locals args)
            (#{"defrecord" "deftype"} n)
            (walk-methods (bind locals (first more)) (rest more))
            (#{"def" "defonce"} n)
            (do (walk-metadata locals target) (walk-all locals more))
            (= "defmethod" n)
            (do (walk locals target)
                (walk locals (first more))
                (walk-function locals (cond-> (rest more) (symbol? (second more)) rest)))
            (and (defining? n) (symbol? target))
            (do (walk-metadata locals target) (walk-function locals more))
            :else (walk-all locals args))))
      (walk [locals form]
        (tag! form)
        (cond
          (symbol? form) (when (or (namespace form) (not (contains? locals (name form))))
                           (use! form))
          (keyword? form) (keyword! form)
          (and (seq? form) (symbol? (first form))) (walk-call locals form)
          (map? form) (walk-map #(walk locals %) form)
          (coll? form) (walk-all locals form)))]
      (walk #{} form))
    {:uses (persistent! @uses) :keywords (persistent! @keywords)}))

;; ---------------------------------------------------------------------------
;; A file

(def ^:private platforms
  {"clj" [:clj] "cljs" [:cljs] "cljc" [:clj :cljs] "cljd" [:cljd] "bb" [:bb]})

(def extensions "Of the files with Clojure code. EDN files hold data."
  (set (keys platforms)))

(defn extension [path]
  (some-> (re-find #"\.([^./]+)$" (str path)) second str/lower-case))

(defn clojure-file?
  "Whether `path` names a file with Clojure code."
  [path]
  (contains? extensions (extension path)))

(defn- read-slices
  "`slices` with the `:form` and `:context` of each for one platform."
  [slices platform]
  (loop [context no-context [{:keys [text] :as slice} & more] slices found []]
    (if-not slice
      (let [own (->> found
                     (mapcat (fn [{:keys [form context]}]
                               (map #(vector (:ns context) %) (declared form))))
                     (reduce (fn [own [ns n]] (update own ns (fnil conj #{}) n)) {}))]
        (mapv #(assoc-in % [:context :own] (get own (get-in % [:context :ns]) #{})) found))
      (let [result (try {:form (read-form text platform (:aliases context))}
                        (catch Exception e {:error (or (ex-message e) (str (class e)))})
                        (catch StackOverflowError _ {:error "Nested too deeply"}))
            context (enter context (:form result))]
        (recur context more (conj found (merge slice result {:context context})))))))

(defn- describe [{:keys [form context]}]
  (let [{:keys [ns requires]} context
        ns-form? (= "ns" (head-name form))
        target (when (seq? form) (second form))]
    (merge (references context form)
           {:ns ns
            :kind (some-> (head-name form) keyword)
            :name (when (symbol? target)
                    (when (or ns-form? (defining? (head-name form))
                              (= "defmethod" (head-name form)))
                      (name target)))
            :defines (if ns-form? #{ns} (into #{} (map #(str ns "/" %)) (defined form)))}
           (when ns-form? {:uses requires}))))

(defn- combine
  "What one form is on several platforms."
  [descriptions]
  (reduce (fn [left right]
            (-> (merge right (into {} (filter (comp some? val)) left))
                (merge (merge-with into
                                   (select-keys left [:uses :keywords :defines])
                                   (select-keys right [:uses :keywords :defines])))))
          descriptions))

(defn- read-all-of
  "`file` of its `slices`."
  [path slices]
  (let [per-platform (mapv #(read-slices slices %) (platforms (extension path) [:clj]))
        forms (apply mapv
                     (fn [& versions]
                       (merge (select-keys (first versions) [:text :line])
                              (combine (map #(try (describe %)
                                                  (catch StackOverflowError _ {}))
                                            ;; A form may exist on one platform only.
                                            (or (seq (filter #(some? (:form %)) versions))
                                                (take 1 versions))))))
                     per-platform)
        error (or (:error (meta slices))
                  (some (fn [{:keys [error line]}] (when error (str error " (line " line ")")))
                        (apply concat per-platform)))]
    (cond-> {:ns (some :ns forms) :forms forms}
      error (assoc :error error))))

(defn file
  "The Clojure file `text`, named `path`, as `{:ns :forms :error}`.

  Each form has its `:text` and `:line`, the namespace `:ns` it is in, its
  `:kind` (the name of what it calls, `:defn`), the short `:name` it defines,
  and the sets `:defines` and `:uses` of `namespace/name` strings and
  `:keywords` of qualified keywords. A `ns` form defines its namespace and uses
  the ones it requires. `:error` says why (part of) the file could not be read."
  [path text]
  (read-all-of path (slices text)))

(defn- sets-up?
  "Whether a slice may say what the names in other forms mean, or which namespace
  they are in. It does unless it plainly calls something else."
  [{:keys [text]}]
  (let [[_ head] (re-find #"^\((?:[^\s()\[\]{}\"';#^@~`,/]+/)?([^\s()\[\]{}\"';#^@~`,/]+)[\s()\[\]{},]" text)]
    (or (nil? head) (contains? #{"ns" "in-ns" "require" "use" "import" "refer-clojure"} head))))

(defn- without
  "`slices` without the `counts` of texts, `{text n}`."
  [slices counts]
  (first (reduce (fn [[left counts] {:keys [text] :as slice}]
                   (if (pos? (long (get counts text 0)))
                     [left (update counts text dec)]
                     [(conj left slice) counts]))
                 [[] counts] slices)))

(defn versions
  "`file` of two versions of a file, without most forms that are the same in both.
  The `:uses` and `:keywords` of the others may lack what only these explain."
  [path before after]
  (let [[old new :as both] (map slices [before after])
        [old-setup new-setup] (map #(mapv :text (filter sets-up? %)) both)
        ;; With one `ns` form at the top, all that follows is in there.
        simple? (and (= old-setup new-setup)
                     (every? #(and (seq %) (sets-up? (first %))) both)
                     (every? #(re-find #"^\((require|use|import)\s" %) (rest new-setup)))
        plain (fn [slices] (frequencies (map :text (remove sets-up? slices))))
        same (when simple? (merge-with min (select-keys (plain old) (keys (plain new))) (select-keys (plain new) (keys (plain old)))))]
    (mapv #(read-all-of path (if simple? (with-meta (without % same) (meta %)) %)) both)))
