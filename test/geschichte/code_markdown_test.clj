(ns geschichte.code-markdown-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.markdown :as markdown]
            [geschichte.repo :as repo]))

(defn- ->bytes ^bytes [text] (.getBytes ^String text "UTF-8"))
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
