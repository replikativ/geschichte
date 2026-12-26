(ns geschichte.git-log-test
  "`log` and `show` against the installed Git, on the same history."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git.command :as command]
            [geschichte.git.history :as history]
            [geschichte.git.local :as local]
            [geschichte.query :as query]
            [geschichte.repo :as repo])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.time Instant]))

(defn- temporary-directory ^File [prefix]
  (.toFile (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn- git
  "Run Git at `directory`. `at` is when it is, in hours, for author and committer."
  [^File directory [authored committed] & args]
  (let [builder (doto (ProcessBuilder. ^java.util.List (into ["git"] args))
                  (.directory directory))
        environment (.environment builder)
        date #(str (+ 1700000000 (* 3600 (long %))) " +0000")]
    (doseq [[name value] {"TZ" "UTC" "GIT_CONFIG_GLOBAL" "/dev/null" "GIT_CONFIG_NOSYSTEM" "1"
                          "GIT_AUTHOR_DATE" (date authored)
                          "GIT_COMMITTER_DATE" (date committed)}]
      (.put environment name value))
    (let [process (.start builder)
          errors (future (slurp (.getErrorStream process)))
          output (slurp (.getInputStream process))]
      (when-not (zero? (.waitFor process))
        (throw (ex-info "Git failed" {:args args :output output :error @errors})))
      output)))

(def ^:private body
  (str/join "\n" (map #(str "(defn function-" % " []\n  " % ")\n") (range 30))))

(defn- native-history
  "Two branches with commits of both in turn, one of them rebased; a file that is
  renamed, one that is deleted, merges with and without changes of their own."
  []
  (let [root (temporary-directory "geschichte-log-")
        hour (atom 0)
        write! (fn [path text]
                 (let [file (io/file root path)] (io/make-parents file) (spit file text)))
        run! (fn [& args] (apply git root [@hour @hour] args))
        commit! (fn [message & {:keys [written author]}]
                  (swap! hour inc)
                  (run! "add" "-A")
                  (apply git root [(or written @hour) @hour]
                         (cond-> ["commit" "-q" "--allow-empty" "-m" message]
                           author (into ["--author" author]))))]
    (run! "init" "-q" "-b" "main")
    (run! "config" "user.name" "Ada")
    (run! "config" "user.email" "ada@example.test")
    ;; What Geschichte does for Lisps by itself.
    (run! "config" "diff.lisp.xfuncname" "^(\\(.*)$")
    (spit (io/file root ".git" "info" "attributes") "*.clj diff=lisp\n")
    (write! "src/core.clj" body)
    (write! "README.md" "one\n")
    (commit! "Start")
    (write! "src/util.clj" "(def answer 41)\n")
    (commit! "Add an answer\n\nIt is not right yet.  \n\tMore of it later.\n")
    (run! "checkout" "-q" "-b" "side")
    (write! "src/util.clj" "(def answer 42)\n")
    (commit! "Fix the answer (it was 41)" :written 0 :author "Grace <grace@example.test>")
    (run! "checkout" "-q" "main")
    (write! "README.md" "one\ntwo\n")
    (commit! "Say more")
    (run! "checkout" "-q" "side")
    (run! "mv" "src/core.clj" "src/main.clj")
    (write! "src/main.clj" (str/replace body "(defn function-7 " "(defn function-seven "))
    (commit! "Rename core\nto main")
    (run! "checkout" "-q" "main")
    (io/delete-file (io/file root "README.md"))
    (write! "docs/readme.md" "one\ntwo\nthree\n")
    (commit! "Move the readme" :written 2)
    (swap! hour inc)
    (run! "merge" "-q" "--no-edit" "side")
    (run! "tag" "v1")
    (run! "checkout" "-q" "-b" "other" "main~1")
    (write! "docs/readme.md" "one\ntwo\n3\n")
    (commit! "Other words")
    (run! "checkout" "-q" "main")
    (write! "docs/readme.md" "one\ntwo\nTHREE\n")
    (commit! "Loud words")
    (swap! hour inc)
    (try (run! "merge" "-q" "other") (catch Exception _))
    (write! "docs/readme.md" "one\ntwo\n3!\n")
    (commit! "Merge other")
    (write! "src/main.clj" (str body "\n(def end true)\n"))
    (commit! "Add an end")
    ;; Tags, as only the branch checked out is a branch after an import.
    (run! "tag" "left" "side")
    (run! "tag" "right" "other")
    root))

(defn- with-imported [root options f]
  (let [config {:store {:backend :memory :id (random-uuid)}
                :schema-flexibility :write :keep-history? true :commit-graph? true}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (try
        (repo/init! conn)
        (local/import! conn root (merge {:remote "origin"} options))
        (f conn #(let [{:keys [exit stdout stderr]}
                       (command/execute {:conn conn :root "/project" :config (atom {})
                                         :repo-relative identity}
                                        (vec %&))]
                   (if (zero? exit) stdout (str "failed: " stderr))))
        (finally (d/release conn) (d/delete-database config))))))

(defn- without-ids
  "Geschichte's commits have other ids than Git's."
  [text]
  (-> text
      (str/replace #"[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}|\b[0-9a-f]{40}\b" "<id>")
      (str/replace #"(?m)^Merge: .*" "Merge:")
      (str/replace #"(?m)^[0-9a-f]{8} " "<id> ")
      ;; Blobs have Git's ids, but always seven digits of them.
      (str/replace #"(?m)^index ([0-9a-f]{7})[0-9a-f]*\.\.([0-9a-f]{7})[0-9a-f]*" "index $1..$2")))

(def ^:private subjects "--format=%at %ct %an %cn %s")

(def ^:private commands
  [["log"]
   ["log" subjects]
   ["log" subjects "-n" "3"]
   ["log" subjects "--skip=2" "-3" "--reverse"]
   ["log" subjects "--first-parent"]
   ["log" subjects "--merges"]
   ["log" subjects "--no-merges" "-4"]
   ["log" subjects "--all"]
   ["log" subjects "v1"]
   ["log" subjects "v1..main"]
   ["log" subjects "left...right"]
   ["log" subjects "main" "^left"]
   ["log" subjects "left" "right"]
   ;; What selects comes before the limit.
   ["log" subjects "--grep=ANSWER" "-i"]
   ["log" subjects "--grep=(it was 41)" "-1"]
   ["log" subjects "-E" "--grep=^(Fix|Say)"]
   ["log" subjects "--grep=\\(Fix\\|Say\\)" "--grep" "Rename"]
   ["log" subjects "--grep=the" "--all-match" "--grep=answer"]
   ["log" subjects "--grep=the" "--invert-grep"]
   ["log" subjects "--author=grace"  "-i"]
   ["log" subjects "--author" "Grace" "-1"]
   ["log" subjects "--since=2023-11-15T01:00:00" "--until" "2023-11-15 04:00"]
   ["log" subjects "-S" "answer 41"]
   ["log" subjects "-Sanswer 42" "-1"]
   ["log" subjects "-S" "function-7"]
   ["log" subjects "--diff-filter=R"]
   ["log" subjects "--diff-filter=D" "--no-renames"]
   ["log" subjects "--diff-filter=a"]
   ;; Merges that took a file from one side lead only there.
   ["log" subjects "--" "src/util.clj"]
   ["log" subjects "--" "docs/readme.md"]
   ["log" subjects "--" "src"]
   ["log" subjects "-2" "--" "README.md" "docs"]
   ["log" subjects "v1.." "--" "docs"]
   ["log" subjects "--first-parent" "--" "src/util.clj"]
   ["log" subjects "--" "src/core.clj"]
   ["log" subjects "--follow" "--" "src/main.clj"]
   ["log" subjects "src/main.clj"]
   ["log" "--oneline"]
   ["log" "--oneline" "--stat"]
   ["log" "--stat"]
   ["log" "--stat" "-p"]
   ["log" "-p"]
   ["log" "-p" "--reverse" "-3"]
   ["log" "-p" "--follow" "--" "src/main.clj"]
   ["log" "--name-only"]
   ["log" "--name-status" "--first-parent"]
   ["log" "--format=%s" "--name-only"]
   ["log" "--format=" "--name-status"]
   ["log" "--pretty=format:%s"]
   ["log" "--pretty=format:%s" "--name-only"]
   ["log" "--pretty=tformat:%s"]
   ["log" "--pretty=oneline"]
   ["log" "--pretty=short"]
   ["log" "--pretty=full"]
   ["log" "--pretty=fuller"]
   ["log" "--date=short" "--format=%ad %cd %as %cs %aD"]
   ["log" "--date=iso" "-3"]
   ["log" "--format=%s%d" "-1" "v1"]
   ["show"]
   ["show" "v1"]
   ["show" "--stat" "v1"]
   ["show" "--name-status" "left"]
   ["show" "--oneline" "left"]
   ["show" "-s" "left"]
   ["show" "--format=%s" "--name-only" "main~2^2"]
   ["show" "main:docs/readme.md"]
   ["show" "v1~1:README.md"]])

(defn- same-as-git [root options]
  (with-imported root options
    (fn [_ run]
      (doseq [args commands]
        (testing (str/join " " args)
          (is (= (try (without-ids (apply git root [0 0] "-c" "core.abbrev=8" args))
                      (catch Exception _ "failed"))
                 (-> (apply run args) without-ids (str/replace #"(?s)^failed: .*" "failed")))))))))

(deftest log-and-show-print-what-git-prints
  (let [root (native-history)]
    (testing "all commits recorded at once"
      (same-as-git root {}))
    (testing "older commits recorded when a command gets to them"
      (same-as-git root {:history-materialization-limit 2}))))

(deftest reading-history-does-not-load-files
  (with-imported (native-history) {}
    (fn [conn run]
      (let [loaded #(d/q '[:find (count ?c) . :where [?c :geschichte.commit/snapshot]] @conn)
            before (loaded)]
        (run "log" "-p" "--stat" "-S" "answer" "--" "src")
        (run "log" "--follow" "src/main.clj")
        (run "show" "v1~1")
        (run "show" "v1~1:README.md")
        (is (= before (loaded)))))))

(deftest commits-made-here-and-imported-ones-are-one-history
  (with-imported (native-history) {}
    (fn [conn run]
      (doseq [[text message] [["(def answer 43)\n" "Third answer"]
                              ["(def answer 44)\n" "Fourth answer"]]]
        (repo/write! conn "src/util.clj" (.getBytes ^String text "UTF-8"))
        (run "add" "-A")
        (run "commit" "-m" message "--author" "Ada <ada@example.test>"))
      (is (= "Fourth answer\nThird answer\nFix the answer (it was 41)\nAdd an answer\n"
             (run "log" "--format=%s" "--" "src/util.clj")))
      (is (= "Fourth answer\nThird answer\n" (run "log" "--format=%s" "-S" "answer 43")))
      (is (str/includes? (run "log" "-1" "-p") "-(def answer 43)\n+(def answer 44)\n"))
      (is (= "Third answer\n" (run "log" "--format=%s" "HEAD~1" "^v1" "--grep" "Third"))))))

(deftest commit-walk-is-lazy-and-bounded
  (with-imported (native-history) {}
    (fn [conn _]
      (let [all (repo/walk conn {:starts [(repo/head-commit conn)]})]
        (is (= 11 (count all)) "without a limit")
        (is (= (take 3 all) (repo/log conn {:limit 3})))
        (is (= (count all) (count (query/commits @conn))))))))

(deftest log-refuses-what-it-does-not-know
  (with-imported (native-history) {}
    (fn [_ run]
      (doseq [[args message] {["log" "--graph"] "--graph"
                              ["log" "nowhere"] "ambiguous argument 'nowhere'"
                              ["log" "--since=whenever"] "cannot read the date"
                              ["log" "--pretty=nice"] "invalid --pretty format"
                              ["log" "--follow"] "exactly one pathspec"
                              ["log" "-E" "--grep=("] "invalid pattern"
                              ["log" "-n" "many"] "not an integer"}]
        (is (str/includes? (apply run args) message) args)))))

(deftest dates-that-select-commits
  (let [now (Instant/parse "2026-03-31T12:00:00Z")]
    (doseq [[text expected] {"2026-01-02" "2026-01-02T00:00:00Z"
                             "2026-01-02 03:04" "2026-01-02T03:04:00Z"
                             "2026-01-02T03:04:05+02:00" "2026-01-02T01:04:05Z"
                             "2026-01-02 03:04:05 -0100" "2026-01-02T04:04:05Z"
                             "3 days ago" "2026-03-28T12:00:00Z"
                             "2.weeks" "2026-03-17T12:00:00Z"
                             "1 month ago" "2026-02-28T12:00:00Z"
                             "a year ago" "2025-03-31T12:00:00Z"
                             "yesterday" "2026-03-30T12:00:00Z"
                             "today" "2026-03-31T00:00:00Z"
                             "1700000000" "2023-11-14T22:13:20Z"}]
      (is (= expected (str (.toInstant (history/parse-date text now)))) text))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot read the date"
                          (history/parse-date "2026-13-45" now)))))
