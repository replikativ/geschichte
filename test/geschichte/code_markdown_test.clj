(ns geschichte.code-markdown-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.markdown :as markdown]
            [geschichte.repo :as repo]))

(defn- ->bytes ^bytes [text] (.getBytes ^String text "UTF-8"))
(defn- read-text [path & lines] ((:read markdown/reader) path (->bytes (str/join "\n" lines))))
(defn- named [file name] (first (filter #(= name (:name %)) (:forms file))))

(deftest sections-and-their-names
  (let [file (read-text "notes/Plan.md"
                        "Before." "" "# The `diff` *function* of [x](y.md)" "One." "- Claim ^c-1" ""
                        "## Same" "" "```" "# no heading" "```" "" "## Same" "" "Costs?" "===" "| a |" "|---|" "" "^t-1" "")]
    (is (= [[:document nil "Before."]
            [:section "The diff function of x" "# The `diff` *function* of [x](y.md)\nOne.\n- Claim ^c-1"]
            [:section "Same" "## Same\n\n```\n# no heading\n```"]
            [:section "Same" "## Same"]
            [:section "Costs?" "Costs?\n===\n| a |\n|---|\n\n^t-1"]]
           (map (juxt :kind :name :text) (:forms file))))
    (is (nil? (:error file)))
    (is (= [#{"notes/Plan.md" "[[plan]]" "[[notes/plan]]"}
            #{"notes/Plan.md#The diff function of x" "notes/Plan.md#the-diff-function-of-x"
              "[[plan#the-diff-function-of-x]]" "notes/Plan.md#^c-1" "[[plan#^c-1]]"}
            #{"notes/Plan.md#Same" "notes/Plan.md#same" "[[plan#same]]"}
            #{"notes/Plan.md#Same" "notes/Plan.md#same-1" "[[plan#same-1]]"}
            #{"notes/Plan.md#Costs?" "notes/Plan.md#costs" "[[plan#costs]]" "notes/Plan.md#^t-1" "[[plan#^t-1]]"}]
           (map :defines (:forms file)))))
  (testing "an empty file and one with other line ends"
    (is (= [#{"a.md" "[[a]]"}] (map :defines (:forms (read-text "a.md" "")))))
    (is (= ["A" "B"] (map :name (rest (:forms (read-text "a.md" "\uFEFF# A\r\nx\r\n\r\n# B\r\n"))))))))

(deftest links-and-code-are-used
  (let [uses (fn [& lines] (:uses (first (:forms (apply read-text "notes/a.md" lines)))))]
    (is (= #{"b.md" "notes/c d.md#two-words" "notes/a.md#here" "budget.xlsx"}
           (uses "[1](../b.md) [2](c%20d.md#Two-Words) [3](#here) [4][ref] [5](https://x.org/a.md) [6](mailto:a@b.c) <https://y.org>"
                 "" "[ref]: /budget.xlsx \"Title\"")))
    (is (= #{"[[plan]]" "[[plan#open-questions]]" "[[projects/plan]]" "[[plan#^c-1]]" "[[chart.svg]]" "notes/a.md#top"}
           (uses "[[Plan#Costs#Open questions|x]] [[projects/Plan.md#^c-1]] ![[chart.svg]] [[#Top]] `[[no]]`" "<!-- [[no]] -->")))
    (is (= #{} (uses "[bad](a%ZZ.md) [root](/) [[]]")))
    (let [form (first (:forms (read-text "a.md" "`my.ns/f!` `my.ns` `f` `:my/key` `:plain` `(my.ns/g)`" "" "    my.ns/block")))]
      (is (= [#{"my.ns/f!"} #{:my/key}] ((juxt :uses :keywords) form))))))

(deftest properties-are-forms
  (let [file (read-text "a.md" "---" "status: draft" "tags: [x, y]" "owner: \"[[People/Sam|Sam]]\"" "aliases: [The Plan]" "7: n" "---" "Text")]
    (is (= ["status: draft" "tags:\n- x\n- y"] (map #(:text (named file %)) ["status" "tags"])))
    (is (= #{"a.md#property-status"} (:defines (named file "status"))))
    (is (= #{"[[people/sam]]"} (:uses (named file "owner"))))
    (is (named file "7"))
    (is (= [#{"a.md" "[[a]]" "[[the plan]]"} "Text"] ((juxt :defines :text) (first (:forms file))))))
  (testing "what is not valid is kept as text"
    (let [file (read-text "a.md" "---" "a: [" "---" "# Text")]
      (is (= "Properties are no valid YAML" (:error file)))
      (is (= ["" "a: [" "# Text"] (map :text (:forms file)))))
    (is (:error (read-text "a.md" "---" "- a" "---")))
    (is (= "---\na: 1" (:text (first (:forms (read-text "a.md" "---" "a: 1"))))))
    (is (:error (read-text "a.md" "---" "x: !!java.net.URL [https://example.org]" "---")))))

(deftest files-that-cannot-be-read
  (is (thrown-with-msg? Exception #"Not UTF-8" ((:read markdown/reader) "a.md" (byte-array [(unchecked-byte 0xff)]))))
  (is (thrown-with-msg? Exception #"limit" (read-text "a.md" (str (apply str (repeat 200 "> ")) "x"))))
  (is (< 20000 (count (:text (first (:forms (read-text "a.md" (apply str (repeat 15000 "*a* "))))))))
      "More than an editor takes"))

(deftest changes-between-versions
  (let [old "---\nstatus: draft\nowner: Ada\n---\n# Scope\nOne.\n\n# Costs\n100, see [[#Scope]].\n"
        new "---\nstatus: final\nowner:   Ada\n---\n# Scope\nTwo.\n\n# New\n\n# Costs\n100, see [[#Scope]].\n"
        {:keys [changes affected]} (code/diff "a.md" (->bytes old) (->bytes new) {:readers [markdown/reader]})]
    (is (= #{["status" "status: draft" "status: final"] ["Scope" "# Scope\nOne." "# Scope\nTwo."] ["New" nil "# New"]}
           (set (map (juxt :name :before :after) changes))))
    (is (= ["Costs"] (map :name affected)))))

(deftest markdown-in-the-index
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? true}
        _ (d/create-database config)
        conn (d/connect config)
        opts {:readers [code/clojure markdown/reader]}
        commit! (fn [message files]
                  (doseq [[path text] files] (repo/write! conn path (->bytes text)))
                  (repo/stage! conn (keys files))
                  (repo/commit! conn {:message message}))]
    (try
      (repo/init! conn)
      (commit! "One" {"src/a.clj" "(ns a)\n(defn f [] 1)\n(defn g [] (f))"
                      "doc/guide.md" "# Use\nCall `a/f`.\n\n# Other\nSee [use](#use) and [[Notes]]."
                      "notes.md" "---\nstatus: draft\n---\nSee [the guide](doc/guide.md#use)."})
      (is (= {} (:unreadable (code/index! conn opts))))
      (commit! "Two" {"doc/guide.md" "# Use\nJust call `a/f`.\n\n# Other\nSee [use](#use) and [[Notes]]."
                      "notes.md" "---\nstatus: final\n---\nSee [the guide](doc/guide.md#use)."})
      (code/index! conn opts)
      (is (= #{["src/a.clj" "g"] ["doc/guide.md" "Use"]} (set (map (juxt :path :name) (code/uses conn "a/f" opts)))))
      (is (= #{["doc/guide.md" "Other"] ["notes.md" nil]}
             (set (map (juxt :path :name) (code/uses conn "doc/guide.md#use" opts)))))
      (is (= ["doc/guide.md"] (map :path (code/uses conn "[[notes]]" opts))))
      (is (= [["One" "status: draft"] ["Two" "status: final"]]
             (map (juxt :message :after) (code/history @conn "notes.md#property-status"))))
      (is (= ["One" "Two"] (map :message (code/history @conn "doc/guide.md#Use"))))
      (finally (d/release conn) (d/delete-database config)))))
