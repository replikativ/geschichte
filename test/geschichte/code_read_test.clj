(ns geschichte.code-read-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [geschichte.code.read :as read]))

(defn- forms [path & lines] (:forms (read/file path (str/join "\n" lines))))

(defn- uses
  "What `source` uses, in a namespace with a few requires."
  [source]
  (-> (forms "a.clj"
             "(ns app.core (:refer-clojure :exclude [replace])"
             "  (:require [lib.a :as a :refer [one] :rename {two deux}] [lib [b :as b]]))"
             "(declare own)"
             source)
      last :uses))

(deftest forms-are-cut-exactly
  (let [text "#!/usr/bin/env bb\n;; note\n(def a 1) (def b \")\") ; end\n#_(def gone 1)\n(def c [\\( \\newline #\"[)\\\"]\"])\r\n'x"
        slices (read/slices text)]
    (is (= ["(def a 1)" "(def b \")\")" "(def c [\\( \\newline #\"[)\\\"]\"])" "'x"]
           (map :text slices)))
    (is (= [3 3 5 6] (map :line slices)))
    (is (nil? (meta slices))))
  (testing "with every reader prefix"
    (doseq [form ["#'a/b" "`(a ~b ~@c)" "@a" "^:private ^{:a 1} x" "#^String x" "#(f %1 %&)"
                  "#{1 2}" "##Inf" "#inst \"2020-01-01\"" "#:a{:b 1}" "#::{:b 1}" "#::a{:b 1}"
                  "#?(:clj 1)" "#?@(:clj [1])" "[a #_b]" "#_ #_ a b (c)" "{:a 'b'}" "\\)" "a#"]]
      (let [slices (read/slices (str "(before)\n" form "\n(after)"))]
        (is (= "(after)" (:text (last slices))) form)
        (is (= 3 (count slices)) form))))
  (testing "until the brackets no longer match"
    (are [text error] (let [slices (read/slices (str "(a) " text))]
                        (and (= ["(a)"] (map :text slices)) (= error (:error (meta slices)))))
      "(b" "Unclosed bracket"
      "(b]" "Unmatched closing bracket"
      ")" "Unmatched closing bracket"
      "\"b" "Unclosed string"
      "'" "A form is missing")))

(deftest names-are-resolved
  (are [source expected] (= expected (uses source))
    "(a/f one deux b/g)" #{"lib.a/f" "lib.a/one" "lib.a/two" "lib.b/g"}
    "(own map replace)" #{"app.core/own" "clojure.core/map"}
    "(other.ns/f clojure.core/inc)" #{"other.ns/f" "clojure.core/inc"}
    ;; Java
    "(String. (.close x) Math/PI (java.util.UUID/randomUUID) (. x count))" #{}
    ;; Quoted names that say where they are from
    "'(a/f map lib.x/g)" #{"lib.a/f" "lib.x/g"}
    "#'own" #{"app.core/own"}
    "`(one ~b/g own x#)" #{"lib.a/one" "lib.b/g" "app.core/own"}
    ;; In the metadata of a defined name
    "(defn ^{:cost one :own/cost 1} own [x] x)" #{"clojure.core/defn" "lib.a/one"}
    "(def ^{:tag String :cost b/g} own 1)" #{"lib.b/g"}
    "unknown" #{}))

(deftest local-names-are-left-out
  (are [source expected] (= expected (uses source))
    "(defn own [one {:keys [deux] :or {deux b/g}} & map] (one deux map))"
    #{"clojure.core/defn" "lib.b/g"}
    "(defn own ([one] one) ([x y] (one x)))" #{"clojure.core/defn" "lib.a/one"}
    "(let [one (one 1)] (one 2))" #{"clojure.core/let" "lib.a/one"}
    "(do (let [one 1] one) (own))" #{"clojure.core/let" "app.core/own"}
    "(for [one [1] :let [deux one] :when deux] (own deux))" #{"clojure.core/for" "app.core/own"}
    "(fn one [x] (one x))" #{"clojure.core/fn"}
    "#(own %1 one)" #{"app.core/own" "lib.a/one"}
    "(letfn [(one [x] (deux x))] (one 1))" #{"clojure.core/letfn" "lib.a/two"}
    "(try (own) (catch Exception one one))" #{"app.core/own"}
    "(case x one 1 (own))" #{"clojure.core/case" "app.core/own"}
    ;; An alias is not hidden by a local name.
    "(let [f 1] (a/f f))" #{"clojure.core/let" "lib.a/f"}
    "(defrecord R [one] a/P (own [this deux] (deux one b/g)))"
    #{"clojure.core/defrecord" "lib.a/P" "lib.b/g"}
    "(defmethod one :k [own] (deux own))" #{"clojure.core/defmethod" "lib.a/one" "lib.a/two"}
    ;; What is threaded comes first in each step.
    "(cond-> x own (as-> deux (one deux)))" #{"clojure.core/cond->" "clojure.core/as->" "app.core/own" "lib.a/one"}
    "(-> x (as-> own (one own)) (as-> [own] (own)))" #{"clojure.core/->" "clojure.core/as->" "lib.a/one"}
    "(some-> x (case one 1 (own)))" #{"clojure.core/some->" "clojure.core/case" "app.core/own"}
    ;; Macros nobody told us about
    "(a/when-let [one 1] one)" #{"lib.a/when-let"}
    "(a/go-loop [one 1] (recur one))" #{"lib.a/go-loop"}
    "(a/deftask own [one] (deux one))" #{"lib.a/deftask" "lib.a/two"}))

(deftest definitions
  (let [defines (fn [source] (:defines (last (forms "a.clj" "(ns app)" source))))]
    (are [source expected] (= expected (defines source))
      "(defn- ^:x f [] 1)" #{"app/f"}
      "(defrecord R [a])" #{"app/R" "app/->R" "app/map->R"}
      "(deftype T [a])" #{"app/T" "app/->T"}
      "(defprotocol P (open [this]) (close [this]))" #{"app/P" "app/open" "app/close"}
      "(do (def a 1) (when b (def c 1)))" #{"app/a" "app/c"}
      "(with-options {:a 1} (defn f [] (def g 1)) (deferred x))" #{"app/f"}
      "(comment (def a 1))" #{}
      "(defmethod f :x [] 1)" #{}
      "(declare f)" #{}
      "(default-value x)" #{}))
  (is (= {:kind :ns :name "app" :defines #{"app"} :uses #{"lib.a" "lib.b"}}
         (select-keys (first (forms "a.clj" "(ns app \"Doc\" (:require lib.a [lib.b :as b] [lib.c :as-alias c]))"))
                      [:kind :name :defines :uses]))))

(deftest types-are-followed
  (let [uses (fn [source]
               (disj (:uses (last (forms "a.clj"
                                         "(ns app.my-core (:require [lib.my-types :as t :refer [Referred]])"
                                         "  (:import [lib.my_types T P] lib.my_types.Q (java.util UUID) [lib.unknown Z]))"
                                         "(deftype Own [])"
                                         source)))
                     "clojure.core/defn" "clojure.core/fn" "clojure.core/instance?"))]
    (are [source expected] (= expected (uses source))
      "(Own. 1)" #{"app.my-core/Own"}
      "(new Own 1)" #{"app.my-core/Own"}
      "(instance? T (Q. 1))" #{"lib.my-types/T" "lib.my-types/Q"}
      "(t/T. (Referred. 1))" #{"lib.my-types/T" "lib.my-types/Referred"}
      "(lib.my_types.T. app.my_core.Own)" #{"lib.my-types/T" "app.my-core/Own"}
      "(fn ^P [^Own x ^T [y]] (.close ^Q (x)))"
      #{"app.my-core/Own" "lib.my-types/T" "lib.my-types/P" "lib.my-types/Q"}
      "(defn ^Own f [])" #{"app.my-core/Own"}
      "(extend-type Own P (close [_]))" #{"clojure.core/extend-type" "app.my-core/Own" "lib.my-types/P"}
      ;; Java's
      "(UUID. (Z. 1) ^String x ^long y ^java.util.Date z (java.util.Date.) (.. x y))" #{"clojure.core/.."})))

(deftest keywords-are-resolved
  (let [keywords (fn [source]
                   (:keywords (last (forms "a.clj" "(ns app (:require [lib.a :as a]))" source))))]
    (are [source expected] (= expected (keywords source))
      "(f :plain :user/id ::own ::a/x ::unknown/y)" #{:user/id :app/own :lib.a/x :unknown/y}
      "'[:find ?e :where [?e :user/id]]" #{:user/id}
      "(fn [{:user/keys [name] ::a/keys [x]}] name)" #{:user/name :lib.a/x}
      "#:user{:id 1}" #{:user/id})))

(deftest both-platforms-of-a-file-are-read
  (let [source ["(ns app (:require #?(:clj [jvm.io :as io] :cljs [node.io :as io])"
                "                   [clojure.test :as t #?@(:cljs [:refer-macros [is]])]))"
                "#?(:clj (defn both [] (io/read)) :cljs (defn both [] (io/read 1)))"
                "#?(:cljs (def only {:a 1 #?@(:cljs [:b 2])}))"
                "(io/write)"]
        [ns-form both only write] (apply forms "a.cljc" source)]
    (is (= #{"jvm.io" "node.io" "clojure.test"} (:uses ns-form)))
    (is (= #{"app/both"} (:defines both)))
    (is (= "both" (:name both)))
    (is (= #{"jvm.io/read" "node.io/read" "clojure.core/defn"} (:uses both)))
    (is (= [:def #{"app/only"}] ((juxt :kind :defines) only)))
    (is (= #{"jvm.io/write" "node.io/write"} (:uses write)))
    (is (= #{"jvm.io/write"} (:uses (last (apply forms "a.clj" source)))))))

(deftest one-unreadable-form-does-not-hide-the-others
  (let [{:keys [ns forms error]} (read/file "a.clj" "(ns app)\n(def a {:x})\n#=(println 1)\n(def b #my/tag [1])")]
    (is (= "app" ns))
    (is (= 4 (count forms)))
    (is (= #{"app/b"} (:defines (last forms))))
    (is (str/ends-with? error "(line 2)")))
  (testing "nor does deep nesting"
    (is (some? (:error (read/file "a.clj" (str "(def a 1) " (apply str (repeat 100000 "(")))))))))
