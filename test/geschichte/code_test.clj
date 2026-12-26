(ns geschichte.code-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.command :as command]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.receive-pack-server :as server]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]))

(defn- with-repository [f]
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
                :keep-history? true :commit-graph? true}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (try
        (repo/init! conn)
        (f conn)
        (finally (d/release conn) (d/delete-database config))))))

(defn- git! [conn & args]
  (let [{:keys [exit] :as result} (command/execute {:conn conn :config (atom {})} (vec args))]
    (when-not (zero? exit) (throw (ex-info "Command failed" result)))
    result))

(defn- commit!
  "Commit `files`, a map of paths to the lines of text or nil to delete."
  [conn message files & [options]]
  (doseq [[path lines] files]
    (if lines
      (repo/write! conn path (.getBytes ^String (str/join "\n" lines) "UTF-8"))
      (repo/remove! conn path)))
  (repo/stage-all! conn)
  (repo/commit! conn (merge {:message message :author "Ada <ada@example.org>"} options)))

(def ^:private a ["(ns app.a)" "" "(defn f [x] (inc x))" "(defn g [] (f 1))"])
(def ^:private b ["(ns app.b (:require [app.a :as a]))" "(defn h [] (a/f 2))"])

(defn- places [found] (mapv (juxt :path :line :name) found))
(defn- messages [db var] (mapv :message (code/history db var)))

(defn- all-forms
  "The definitions in the files of an indexed ref."
  [db ref]
  (set (d/q '[:find [?defined ...] :in $ ?name
              :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
              [?file :code.file/forms ?form] [?form :code.form/defines ?defined]]
            db ref)))

(def ^:private main "refs/heads/main")

(deftest an-empty-repository
  (with-repository
    (fn [conn]
      (is (= {:ref main :commit nil :commits 0 :unreadable {}} (code/index! conn)))
      (is (= [] (code/uses conn "app.a/f"))))))

(deftest follows-a-repository
  (with-repository
    (fn [conn]
      (commit! conn "one" {"src/app/a.clj" a "README.md" ["(not code)"]})
      (commit! conn "two" {"src/app/b.clj" b})
      (is (= 2 (:commits (code/index! conn))))
      (is (= [["src/app/a.clj" 4 "g"] ["src/app/b.clj" 2 "h"]] (places (code/uses conn "app.a/f"))))
      (is (= [["src/app/a.clj" 3 "f"]] (places (code/definitions conn "app.a/f"))))
      (is (= [["src/app/b.clj" 1 "app.b"]] (places (code/uses conn "app.a"))))
      (testing "and does nothing without new commits"
        (let [before (d/commit-id @conn)]
          (is (zero? (:commits (code/index! conn))))
          (is (= before (d/commit-id @conn)))
          (is (= #{"app.a" "app.a/f" "app.a/g" "app.b" "app.b/h"} (all-forms @conn main)))))
      (testing "when a definition changes, moves within its file and goes away"
        (commit! conn "three" {"src/app/a.clj" (assoc a 1 "\n\n" 2 "(defn f [x] (dec x))")})
        (is (= 1 (:commits (code/index! conn))))
        (is (= [["src/app/a.clj" 5 "f"]] (places (code/definitions conn "app.a/f"))))
        (is (str/includes? (:text (first (code/definitions conn "app.a/f"))) "dec"))
        (commit! conn "four" {"src/app/a.clj" (subvec a 0 1)})
        (code/index! conn)
        (is (= [] (code/definitions conn "app.a/f")))
        (is (= ["one" "three" "four"] (messages @conn "app.a/f")))
        (is (= [[nil "(defn f [x] (inc x))"]
                ["(defn f [x] (inc x))" "(defn f [x] (dec x))"]
                ["(defn f [x] (dec x))" nil]]
               (map (juxt :before :after) (code/history @conn "app.a/f")))))
      (testing "when a file is deleted"
        (commit! conn "five" {"src/app/b.clj" nil})
        (code/index! conn)
        (is (= #{"app.a"} (all-forms @conn main)))
        (is (= ["two" "five"] (messages @conn "app.b/h")))))))

(deftest history-follows-ancestry-not-time
  (with-repository
    (fn [conn]
      ;; As after a rebase, which keeps the times of the authors.
      (doseq [[message time] [["1" 5000] ["2" 3000] ["3" 3000] ["4" 1000] ["5" 3000]]]
        (commit! conn message {"a.clj" ["(ns a)" (str "(def v " message ")")]}
                 {:time (java.util.Date. (long time))}))
      (code/index! conn)
      (is (= ["1" "2" "3" "4" "5"] (messages @conn "a/v")))
      (commit! conn "6" {"a.clj" ["(ns a)" "(def v 6)"]} {:time (java.util.Date. 0)})
      (code/index! conn)
      (let [history (code/history @conn "a/v")]
        (is (= "6" (:message (peek history))))
        (is (= (map :after (butlast history)) (map :before (rest history))))))))

(deftest keywords-lead-to-the-code-using-an-attribute
  (with-repository
    (fn [conn]
      ;; Two keywords, the first naming a unique attribute of the database.
      (commit! conn "one" {"a.clj" ["(ns a)" "(def q '[:geschichte.commit/id :user/name])"]
                           "b.clj" ["(ns b)" "(def q #:user{:name 1})"]})
      (code/index! conn)
      (is (= [["a.clj" 2 "q"]] (places (code/uses conn :geschichte.commit/id))))
      (is (= [["a.clj" 2 "q"] ["b.clj" 2 "q"]] (places (code/uses conn :user/name)))))))

(deftest branches-and-merges
  (with-repository
    (fn [conn]
      (commit! conn "base" {"a.clj" a})
      (git! conn "switch" "-c" "topic")
      (commit! conn "on topic" {"b.clj" b})
      (git! conn "switch" "main")
      (commit! conn "on main" {"c.clj" ["(ns app.c)" "(def c 1)"]})
      (git! conn "merge" "topic" "-m" "merge")
      (is (= 4 (:commits (code/index! conn))))
      (testing "a merge did not make what it brings together"
        (is (= ["on topic"] (messages @conn "app.b/h")))
        (is (= ["on main"] (messages @conn "app.c/c"))))
      (testing "refs are indexed next to each other"
        (is (= 0 (:commits (code/index! conn {:ref "refs/heads/topic"}))))
        (is (= [] (code/definitions conn "app.c/c" {:ref "refs/heads/topic"})))
        (is (= 1 (count (code/definitions conn "app.b/h" {:ref "refs/heads/topic"}))))
        (is (= 1 (count (code/definitions conn "app.b/h")))))
      (testing "and leave the index when they are deleted"
        (git! conn "branch" "-D" "topic")
        (is (nil? (:commit (code/index! conn {:ref "refs/heads/topic"}))))
        (is (= #{} (all-forms @conn "refs/heads/topic")))
        (is (contains? (all-forms @conn main) "app.b/h"))))))

(deftest unreadable-files-are-reported
  (with-repository
    (fn [conn]
      (commit! conn "one" {"a.clj" (conj a "(defn broken")})
      (is (= {"a.clj" "Unclosed bracket"} (:unreadable (code/index! conn))))
      (is (= 1 (count (code/definitions conn "app.a/f"))))
      (commit! conn "two" {"a.clj" a})
      (is (= {} (:unreadable (code/index! conn)))))))

(deftest continues-after-an-interruption
  (with-repository
    (fn [conn]
      (commit! conn "one" {"a.clj" a})
      (commit! conn "two" {"b.clj" b})
      (is (thrown? Exception
                   (with-redefs [code/index-tree! (fn [& _] (throw (Exception. "stopped")))]
                     (code/index! conn))))
      (is (= [] (code/definitions conn "app.a/f")))
      (is (= 0 (:commits (code/index! conn))))
      (is (= 1 (count (code/definitions conn "app.a/f"))))
      (is (= ["one"] (messages @conn "app.a/f"))))))

(deftest received-commits-need-no-checkout
  (with-repository
    (fn [ours]
      (with-repository
        (fn [theirs]
          (with-open [our-objects (store/open ours) their-objects (store/open theirs)]
            (commit! ours "one" {"a.clj" a})
            (commit! ours "two" {"b.clj" b})
            (let [tip (get-in (ls-refs/served-refs our-objects #{main}) [main :oid])
                  out (ByteArrayOutputStream.)]
              (pack-write/write! our-objects (:oids (reachable/missing our-objects [tip] [])) out {})
              (server/update-refs! their-objects [{:ref "refs/heads/topic" :old nil :new tip}]
                                   {:pack (ByteArrayInputStream. (.toByteArray out))})
              (with-redefs [checkout/materialize! (fn [& _] (throw (Exception. "Not needed")))]
                (is (= {:ref "refs/heads/topic" :commit tip :commits 2 :unreadable {}}
                       (code/index! theirs {:ref "refs/heads/topic" :object-store their-objects})))
                (is (= [["a.clj" 4 "g"] ["b.clj" 2 "h"]]
                       (places (code/uses theirs "app.a/f" {:ref "refs/heads/topic"})))))
              (is (= ["one"] (messages @theirs "app.a/f"))))))))))

(deftest files-are-read-ahead
  (let [asked (atom []) threads (atom #{})
        text (fn [i] (str "(ns a)\n(def x " i ")"))
        slow {:name :clojure :version 1 :extensions #{"clj"}
              :read (fn [path payload]
                      (swap! threads conj (Thread/currentThread))
                      (swap! asked conj (String. ^bytes payload "UTF-8"))
                      (Thread/sleep (long (rand-int 5)))
                      ((:read code/clojure) path payload))}]
    (with-repository
      (fn [conn]
        (doseq [i (range 40)] (commit! conn (str i) {"a.clj" [(text i)]}))
        (is (= 40 (:commits (code/index! conn {:readers [slow]}))))
        (is (= (map text (range 40)) (sort-by #(parse-long (re-find #"\d+" %)) @asked)) "each once")
        (is (or (< 1 (count @threads)) (= 1 (.availableProcessors (Runtime/getRuntime)))))
        (is (= (map str (range 40)) (map :message (code/history @conn "a/x"))) "in the order of the commits")
        (testing "and what a reader throws is what the index does"
          (commit! conn "bad" {"a.clj" [(text 41)]})
          (is (thrown? OutOfMemoryError
                       (code/index! conn {:readers [(assoc slow :read (fn [_ _] (throw (OutOfMemoryError. "test"))))]})))
          (is (= 1 (:commits (code/index! conn {:readers [slow]})))))
        (doseq [^Thread thread @threads] (.join thread 5000))
        (is (not-any? #(.isAlive ^Thread %) @threads) "The threads end with the index")))))

(deftest impact-goes-through-users
  (with-repository
    (fn [conn]
      (commit! conn "one"
               {"src/a.clj" ["(ns a)" "(defn f [])" "(defn g [] (f))" "(defrecord R [x])" "(defn r [] (->R 1))"
                             "(defmulti m :k)" "(defmethod m 1 [_] (f))" "(defn call [] (m {}) ::k)"
                             "(defn loop-a [] (declare loop-b) (loop-b))" "(defn loop-b [] (loop-a))"
                             "(deftype T [] P (p [_] (r)))" "(defn hint [^T x])" "(defn make [] (T.))" "(defn make-2 [] (->T))"]
                "test/b_test.clj" ["(ns b-test (:require [a :as a]))" "(deftest t (a/g))" "(deftest other)"]})
      (code/index! conn)
      (let [impact (fn [var] (mapv (juxt :distance :path :line) (code/impact conn var)))]
        (is (= [[1 "src/a.clj" 3] [1 "src/a.clj" 7] [2 "src/a.clj" 8] [2 "test/b_test.clj" 2]] (impact "a/f")))
        (is (= [[1 "src/a.clj" 5] [2 "src/a.clj" 11] [3 "src/a.clj" 13] [3 "src/a.clj" 14]] (impact "a/R")))
        (is (= [[1 "src/a.clj" 8]] (impact :a/k)))
        (is (= [[1 "src/a.clj" 9]] (impact "a/loop-b")))
        (is (= [[1 "src/a.clj" 11] [2 "src/a.clj" 13] [2 "src/a.clj" 14]] (impact "a/r")) "a hint does not count, what makes one does")
        (is (= [[1 "src/a.clj" 12] [1 "src/a.clj" 13] [1 "src/a.clj" 14]] (impact "a/T")))
        (is (= [] (impact "none/x")))))))

(deftest impact-goes-through-protocols-and-fixtures
  (with-repository
    (fn [conn]
      (commit! conn "one"
               {"src/a.clj" ["(ns a)" "(defprotocol Shape (area [_]) (sides [_]))" "(defn square [x] (* x x))"
                             "(extend-type Long Shape (area [x] (square x)))" "(defrecord Line [x] Shape (sides [_] (inc x)))"
                             "(defn paint [x] (area x))" "(defn setup [f] (f))"]
                "test/a_test.clj" ["(ns a-test (:require [a]))" "(deftest paint (a/paint 1))" "(deftest sides (a/sides 1))"]
                "test/b_test.clj" ["(ns b-test (:require [a] [clojure.test :refer :all]))" "(use-fixtures :each a/setup)" "(defn helper [])" "(deftest one)" "(deftest two)"]})
      (code/index! conn)
      (let [reached (fn [var] (into #{} (comp (filter (comp code/test-file? :path)) (map :name)) (code/impact conn var)))]
        (is (= #{"paint"} (reached "a/square")) "who calls the method that uses it")
        (is (= #{"sides"} (reached "a/Line")))
        (is (= #{nil "one" "two"} (reached "a/setup")) "all tests of a namespace have its fixtures")))))

(deftest names-that-macros-define
  (with-repository
    (fn [conn]
      (commit! conn "one"
               {"src/query.clj" ["(ns query)" "(defn plan [])" "(defn q [] (plan))" "(defn pull [])" "(defn stats [])" "(defn only [])" "(defn alone [])"]
                "src/table.clj" ["(ns table (:require [query]))" "(def operations '{q {:impl query/q} pull {:impl query/pull} info {:impl query/stats}})"]
                "src/api.clj" ["(ns api (:require [table]))" "(defn- arguments [])"
                               "(defmacro emit [] (arguments) `(do ~@(for [[n] table/operations] `(def ~n))))" "(emit)"
                               "(defn check [])" "(check)"]
                "src/shapes.clj" ["(ns shapes)" "(defmacro defshapes [& names])" "(defshapes circle :circle," "           square :square)" "(defshapes line :line)"]
                ;; A table without the namespaces.
                "src/facade.clj" ["(ns facade (:require [query]))" "(defmacro export [])" "(export)"]
                "src/interned.clj" ["(ns interned)" "(defn f [])"]
                "test/api_test.clj" ["(ns api-test (:require [api] [shapes] [facade] [interned]))" "(deftest q (api/q))" "(deftest pull (api/pull))"
                                     "(deftest info (api/info))" "(deftest square shapes/square)" "(deftest line shapes/line)" "(deftest facade (facade/pull) (facade/only))"
                                     "(deftest gone (interned/g) (interned/f))"]})
      (code/index! conn)
      (let [reached (fn [var] (into #{} (comp (filter (comp code/test-file? :path)) (map :name)) (code/impact conn var)))
            seems (fn [var] (mapv (juxt :path :line :generated?) (code/definitions conn var)))]
        (is (= [["src/api.clj" 4 true]] (seems "api/q")))
        (is (= [["src/shapes.clj" 3 true]] (seems "shapes/square")))
        (is (= [["src/shapes.clj" 5 nil]] (seems "shapes/line")) "by the name of the macro")
        (is (= [["src/query.clj" 3 nil]] (seems "query/q")))
        (is (= [] (seems "interned/g") (seems "api/none") (seems "none/x")))
        (testing "what is behind one of them is not behind the others"
          (is (= #{"q"} (reached "query/plan") (reached "query/q")))
          (is (= #{"pull" "facade"} (reached "query/pull"))))
        (testing "nobody else has the name, so it could be any without one"
          (is (= #{"info"} (reached "query/stats"))))
        (testing "all of them come from the macro and the table"
          (is (= #{"q" "pull" "info"} (reached "api/emit") (reached "api/arguments") (reached "table/operations"))))
        (is (= #{"square"} (into #{} (map :name) (code/uses conn "shapes/square"))))
        (testing "what is there without an explanation is said"
          (is (= [["gone" #{"interned/g"}]] (map (juxt :name :unresolved) (code/unresolved conn))))
          (is (= #{"interned/g"} (:unknown (meta (code/impact conn "interned/f")))))
          (is (= #{} (:unknown (meta (code/impact conn "query/q"))))))
        (testing "a name that is passed on is used"
          (is (= ["alone"] (into [] (comp (filter (comp #{"src/query.clj"} :path)) (map :name)) (code/unused conn {:all? true}))))))
      (let [before (:commit (code/index! conn))]
        (commit! conn "two" {"src/shapes.clj" ["(ns shapes)" "(defmacro defshapes [& names])" "(defshapes circle :circle," "           square :box)" "(defshapes line :line)"]
                             "src/api.clj" ["(ns api (:require [table]))" "(defn- arguments [])"
                                            "(defmacro emit [] (arguments) `(do ~@(for [[n] table/operations] `(def ~n))))" "(emit :all)"
                                            "(defn check [])" "(check)"]})
        (let [changes (code/changed conn before (:commit (code/index! conn)))]
          (testing "an edited call is a change, though it has no name"
            (is (= [[:added "src/api.clj" 4] [:edited "src/shapes.clj" 3] [:removed "src/api.clj" nil]]
                   (sort-by first (map (juxt :change :path :line) changes)))))
          (is (= #{"q" "pull" "info" "square"} (into #{} (comp (filter (comp code/test-file? :path)) (map :name)) (code/affected conn changes)))))))))

(deftest rules-for-queries
  (with-repository
    (fn [conn]
      (commit! conn "one"
               {"src/a.clj" ["(ns a (:require [b]))" "(defn f [])" "(defn g [] (f))" "(defrecord R [x] P (p [_] (f)))"
                             "(defn r [] (->R 1))" "(defn hint [^R x])" "(defn alone [])"]
                "src/b.clj" ["(ns b (:require [c]))" "(defn b [] (c/c))"]
                "src/c.clj" ["(ns c (:require [a :as a]))" "(defn c [] (a/g))"]
                "src/d.clj" ["(ns d (:require [a] [clojure.set]))" "(defn d [])"]})
      (code/index! conn)
      (let [affected (fn [name]
                       (set (d/q '[:find [?defined ...] :in $ % ?ref ?name
                                   :where (affected ?ref ?form ?name) [?form :code.form/defines ?defined]]
                                 @conn code/rules main name)))
            required (fn [ns] (set (d/q '[:find [?other ...] :in $ % ?ref ?ns :where (depends-on ?ref ?ns ?other)]
                                        @conn code/rules main ns)))]
        (doseq [name ["a/f" "a/g" "c/c" "a/->R" "a/alone" "none/x"]]
          (is (= (into #{} (mapcat :defines) (code/impact conn name)) (affected name)) name))
        (is (= #{"a/g" "c/c" "b/b" "a/R" "a/->R" "a/map->R" "a/r"} (affected "a/f")))
        (is (= #{"a" "b" "c"} (required "a") (required "d")))
        (is (= #{"a" "b" "c"} (set (d/q '[:find [?ns ...] :in $ % ?ref :where (depends-on ?ref ?ns ?ns)] @conn code/rules main)))
            "circular"))
      (commit! conn "two" {"src/c.clj" ["(ns c)" "(defn c [])"]})
      (code/index! conn)
      (is (empty? (d/q '[:find ?ns :in $ % ?ref :where (depends-on ?ref ?ns ?ns)] @conn code/rules main))
          "what was there before does not count"))))

(deftest unused-definitions
  (with-repository
    (fn [conn]
      (commit! conn "one"
               {"src/a.clj" ["(ns a)" "(defn- once [])" "(def ^:private never 1)" "(defn- self [] (self))"
                             "(defn- tested [])" "(defn- used [])" "(defn public [] (once) (used))" "(defrecord R [])"
                             "(defn -main [])" "(defn ^:export start [])" "(def r (->R))"]
                "test/a_test.clj" ["(ns a-test)" "(deftest t (#'a/tested) r)"]})
      (commit! conn "two" {"src/b.clj" ["(ns b)" "(defn also [] (#'a/once))"]})
      (commit! conn "three" {"src/a.clj" ["(ns a)" "(defn- once [])" "(def ^:private never 1)" "(defn- self [] (self))"
                                          "(defn- tested [])" "(defn- used [])" "(defn public [] (used))" "(defrecord R [])"
                                          "(defn -main [])" "(defn ^:export start [])" "(def r (->R))"]})
      (code/index! conn)
      (let [unused (fn [& [opts]] (mapv (juxt :name (comp :message :since) :tests?) (code/unused conn (assoc opts :since? true))))]
        (is (= [["never" nil nil] ["self" nil nil] ["tested" nil true]] (unused)))
        (commit! conn "four" {"src/b.clj" nil})
        (code/index! conn)
        (is (= [["once" "four" nil] ["never" nil nil] ["self" nil nil] ["tested" nil true]] (unused)))
        (is (= [["once" "four" nil] ["never" nil nil] ["self" nil nil] ["tested" nil true] ["public" nil nil] ["r" nil nil]]
               (unused {:all? true})))))))

(deftest changed-definitions
  (with-repository
    (fn [conn]
      (commit! conn "one" {"src/a.clj" ["(ns a)" "(defn same [])" "(defn edited [] 1)" "(defn gone [])" "(defn moved [])"
                                        "(defn both [] 1)"]
                           "src/b.clj" ["(in-ns 'a)"]})
      (commit! conn "two" {"src/a.clj" ["(ns a)" "(defn new [])" "" "(defn edited [] 2)" "(defn same [])"]
                           "src/b.clj" ["(in-ns 'a)" "(defn moved [])" "(defn both [] 2)"]
                           "src/c.txt" ["no code"]})
      (code/index! conn)
      (let [[from to] (map :commit (concat (code/history @conn "a/gone")))
            rows (code/changed conn from to)]
        (is (= [["src/a.clj" 2 "new" :added nil] ["src/a.clj" 4 "edited" :edited nil]
                ["src/b.clj" 2 "moved" :moved "src/a.clj"] ["src/b.clj" 3 "both" :edited "src/a.clj"]
                ["src/a.clj" nil "gone" :removed nil]]
               (sort-by (juxt #(nil? (second %)) first second) (map (juxt :path :line :name :change :from) rows))))
        (is (= ["(defn edited [] 1)" "(defn edited [] 2)"]
               ((juxt :before :after) (first (filter (comp #{"edited"} :name) rows)))))
        (is (= #{"src/b.clj"} (set (map :path (code/changed conn from to {:wanted? #{"src/b.clj"}})))))
        (is (= 6 (count (code/changed conn nil from))))
        (is (= [] (code/changed conn to to)))))))

(deftest lists-without-reading-files
  (with-repository
    (fn [conn]
      (commit! conn "one" {"src/a.clj" a "src/b.clj" b "src/two.clj" ["(ns two)" "(println 1)" "" "(println 1)" "(defn f" "  [])"]})
      (code/index! conn)
      (let [all (fn [& [opts]]
                  (into {} (for [name ["app.a/f" "app.a" "clojure.core/println" "two/f"], [k f] {:uses code/uses :definitions code/definitions}]
                             [[name k] (f conn name opts)])))
            brief (fn [found] (update-vals found (partial mapv #(-> (assoc % :summary (first (str/split-lines (:text %)))) (dissoc :text)))))
            expected (all)
            retract! (fn [attribute]
                       (d/transact conn (vec (for [{:keys [e a v]} (d/datoms @conn :aevt attribute)] [:db/retract e a v]))))]
        (is (= [["src/a.clj" 4 "g"] ["src/b.clj" 2 "h"]] (places (expected ["app.a/f" :uses]))))
        (is (= [2] (map :line (expected ["clojure.core/println" :uses]))) "of two that are the same, the first")
        (is (= ["(defn f\n  [])"] (map :text (expected ["two/f" :definitions]))))
        (is (= (brief expected) (all {:brief? true})))
        (is (every? #(some? (:code.file/lines %)) (d/q '[:find [(pull ?f [*]) ...] :where [?f :code.file/path]] @conn)))
        (testing "Stored by a version that knew neither lines nor listings"
          (run! retract! [:code.file/lines :code.form/listing :code.ref/layout])
          (is (= expected (all)))
          (is (= (brief expected) (all {:brief? true})))
          (is (not (code/current? conn)))
          (is (= 0 (:commits (code/index! conn))))
          (is (code/current? conn))
          (is (= 3 (count (d/datoms @conn :aevt :code.file/lines))))
          (is (= (count (d/datoms @conn :aevt :code.form/text)) (count (d/datoms @conn :aevt :code.form/listing))))
          (is (= (brief expected) (all {:brief? true}))))
        (testing "Such a version replaced a file, and left the lines"
          (d/transact conn [{:code.file/id "refs/heads/main:src/b.clj"
                             :code.file/lines (str "00000000" (subs (:code.file/lines (d/entity @conn [:code.file/id "refs/heads/main:src/b.clj"])) 8))}])
          (is (= (brief expected) (all {:brief? true}))))
        (commit! conn "two" {"src/b.clj" (into ["; more"] b)})
        (is (not (code/current? conn)))
        (code/index! conn)
        (is (= [["src/a.clj" 4 "g"] ["src/b.clj" 3 "h"]] (places (code/uses conn "app.a/f" {:brief? true}))))))))

(deftest changes-without-reading-what-is-the-same
  (let [plain [(dissoc code/clojure :versions)]
        n ["(ns a (:require [b :as b]))" "(defn f [] 1)" "(defn f [] 1)" "(println 1)" "(def x b/y)"]]
    (doseq [[before after] [[n (assoc n 1 "(defn f [] 2)")]
                            [n (conj n "(defn f [] 1)" "(def z ::b/k)")]
                            [n (assoc n 0 "(ns c)")]
                            [n (into (subvec n 0 2) (into ["(in-ns 'other)"] (subvec n 2)))]
                            [(into ["(def early 1)"] n) n]
                            [n (into n ["(require '[c :as c])" "(def z c/z)"])]
                            [n (conj n "(defn broken [")]
                            [["#?(:clj (ns a) :cljs (ns b))" "(def x 1)"] ["#?(:clj (ns a) :cljs (ns b))" "(def x 1)" "(def y 1)"]]
                            [["(def x 1)"] ["(def y 1)" "(def x 1)"]] [[] n] [n []]]]
      (with-repository
        (fn [conn]
          (commit! conn "one" {"src/a.cljc" before "other.txt" ["1"]})
          (commit! conn "two" {"src/a.cljc" after "other.txt" ["2"]})
          (code/index! conn)
          (let [[from to] (map first (sort-by second (d/q '[:find ?oid ?m :where [?c :geschichte.commit/git-oid ?oid] [?c :geschichte.commit/message ?m]] @conn)))]
            (is (= (code/changed conn from to {:readers plain}) (code/changed conn from to)) (pr-str after))))))))
