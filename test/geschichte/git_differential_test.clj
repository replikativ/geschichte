(ns geschichte.git-differential-test
  "Small semantic oracles against the installed native Git executable.

  Geschichte uses UUID commit identities and Datahike storage, so differential
  tests compare stable user-visible semantics rather than serialized objects."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.cli :as cli]
            [geschichte.bytes :as bytes]
            [geschichte.content :as content]
            [geschichte.historical-source-fixture :as fixture]
            [geschichte.git.command :as command]
            [geschichte.repo :as repo])
  (:import [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute]))

(defn- process [directory & args]
  (let [argv (into-array String (concat ["git" "-C" (str directory)] args))
        process (-> (ProcessBuilder. argv)
                    (.redirectErrorStream true)
                    (.start))
        output (slurp (.getInputStream process))
        exit (.waitFor process)]
    {:exit exit :output output}))

(defn- process-input [directory input & args]
  (let [argv (into-array String (concat ["git" "-C" (str directory)] args))
        process (-> (ProcessBuilder. argv) .start)]
    (with-open [writer (java.io.OutputStreamWriter. (.getOutputStream process)
                                                    "UTF-8")]
      (.write writer ^String input))
    (let [stdout (slurp (.getInputStream process))
          stderr (slurp (.getErrorStream process))
          exit (.waitFor process)]
      {:exit exit :output stdout :error stderr})))

(defn- git-available? []
  (try
    (zero? (:exit (process "." "--version")))
    (catch java.io.IOException _ false)))

(defn- delete-tree! [^Path root]
  (doseq [path (sort-by #(count (str %)) > (file-seq (.toFile root)))]
    (Files/deleteIfExists (.toPath path))))

(defn- native-history! [^Path root]
  (is (zero? (:exit (process root "init" "-q" "-b" "main"))))
  (is (zero? (:exit (process root "config" "user.name" "Ada"))))
  (is (zero? (:exit (process root "config" "user.email" "ada@example.test"))))
  (doseq [[text message] [["one\n" "one"] ["two\n" "two"]
                          ["three\n" "three"]]]
    (spit (.toFile (.resolve root "story.txt")) text)
    (is (zero? (:exit (process root "add" "story.txt"))))
    (is (zero? (:exit (process root "commit" "-q" "-m" message))))))

(defn- geschichte-history! [conn run]
  (repo/init! conn)
  (doseq [[text message] [["one\n" "one"] ["two\n" "two"]
                          ["three\n" "three"]]]
    (repo/write! conn "story.txt" (.getBytes text "UTF-8"))
    (is (zero? (:exit (run ["add" "story.txt"]))))
    (is (zero? (:exit (run ["commit" "-m" message]))))))

(deftest native-git-revision-range-oracle
  (if-not (git-available?)
    (is false "Native Git is required for differential oracle tests")
    (let [root (Files/createTempDirectory
                "geschichte-git-oracle-" (make-array FileAttribute 0))
          cfg {:store {:backend :memory :id (random-uuid)}
               :schema-flexibility :write
               :keep-history? true :commit-graph? true}]
      (d/create-database cfg)
      (let [conn (d/connect cfg)
            run #(command/execute
                  {:conn conn :root "/project"
                   :config (atom {"user.name" "Ada"
                                  "user.email" "ada@example.test"})
                   :repo-relative identity}
                  %)]
        (try
          (native-history! root)
          (geschichte-history! conn run)
          (testing "two-dot log and diff select the same commits and paths"
            (is (= (:output (process root "log" "--format=%s"
                                     "HEAD~2..HEAD"))
                   (:stdout (run ["log" "--format=%s" "HEAD~2..HEAD"]))))
            (is (= (:output (process root "diff" "--name-status"
                                     "HEAD~2..HEAD"))
                   (:stdout (run ["diff" "--name-status"
                                  "HEAD~2..HEAD"])))))
          (testing "ancestry queries use Git's exit-status contract"
            (is (= (:exit (process root "merge-base" "--is-ancestor"
                                   "HEAD~2" "HEAD"))
                   (:exit (run ["merge-base" "--is-ancestor"
                                "HEAD~2" "HEAD"]))))
            (is (= (:exit (process root "merge-base" "--is-ancestor"
                                   "HEAD" "HEAD~2"))
                   (:exit (run ["merge-base" "--is-ancestor"
                                "HEAD" "HEAD~2"])))))
          (testing "three-dot diff compares the right tip with the merge base"
            (is (zero? (:exit (process root "branch" "feature" "HEAD~1"))))
            (is (zero? (:exit (process root "checkout" "-q" "feature"))))
            (spit (.toFile (.resolve root "feature.txt")) "feature\n")
            (is (zero? (:exit (process root "add" "feature.txt"))))
            (is (zero? (:exit (process root "commit" "-q" "-m" "feature"))))
            (is (zero? (:exit (process root "checkout" "-q" "main"))))
            (is (zero? (:exit (run ["branch" "feature" "HEAD~1"]))))
            (is (zero? (:exit (run ["checkout" "feature"]))))
            (repo/write! conn "feature.txt" (.getBytes "feature\n" "UTF-8"))
            (is (zero? (:exit (run ["add" "feature.txt"]))))
            (is (zero? (:exit (run ["commit" "-m" "feature"]))))
            (is (zero? (:exit (run ["checkout" "main"]))))
            (is (= (:output (process root "diff" "--name-status"
                                     "main...feature"))
                   (:stdout (run ["diff" "--name-status"
                                  "main...feature"])))))
          (testing "path filtering applies before max-count"
            (spit (.toFile (.resolve root "other.txt")) "other\n")
            (is (zero? (:exit (process root "add" "other.txt"))))
            (is (zero? (:exit (process root "commit" "-q" "-m" "other"))))
            (repo/write! conn "other.txt" (.getBytes "other\n" "UTF-8"))
            (is (zero? (:exit (run ["add" "other.txt"]))))
            (is (zero? (:exit (run ["commit" "-m" "other"]))))
            (is (= (:output (process root "log" "-1" "--format=%s"
                                     "--" "story.txt"))
                   (:stdout (run ["log" "-1" "--format=%s"
                                  "--" "story.txt"])))))
          (finally
            (d/release conn)
            (d/delete-database cfg)
            (delete-tree! root)))))))

(deftest native-git-diff-format-oracle
  (if-not (git-available?)
    (is false "Native Git is required for differential oracle tests")
    (let [root (Files/createTempDirectory
                "geschichte-git-diff-oracle-" (make-array FileAttribute 0))
          cfg {:store {:backend :memory :id (random-uuid)}
               :schema-flexibility :write
               :keep-history? true :commit-graph? true}]
      (d/create-database cfg)
      (let [conn (d/connect cfg)
            run #(command/execute
                  {:conn conn :root "/project"
                   :config (atom {"user.name" "Ada"
                                  "user.email" "ada@example.test"})
                   :repo-relative identity}
                  %)
            story (.toFile (.resolve root "story.txt"))]
        (try
          (is (zero? (:exit (process root "init" "-q" "-b" "main"))))
          (is (zero? (:exit (process root "config" "user.name" "Ada"))))
          (is (zero? (:exit (process root "config" "user.email"
                                     "ada@example.test"))))
          (repo/init! conn)
          (spit story "one\nsame\nend\n")
          (repo/write! conn "story.txt" (.getBytes "one\nsame\nend\n" "UTF-8"))
          (is (zero? (:exit (process root "add" "story.txt"))))
          (is (zero? (:exit (process root "commit" "-q" "-m" "initial"))))
          (is (zero? (:exit (run ["add" "story.txt"]))))
          (is (zero? (:exit (run ["commit" "-m" "initial"]))))

          (spit story "two\nsame\nend\n")
          (repo/write! conn "story.txt" (.getBytes "two\nsame\nend\n" "UTF-8"))
          (testing "ordinary patches, context controls, raw and numstat match Git"
            (doseq [args [["diff"] ["diff" "-U0"]
                          ["diff" "-u"]
                          ["diff" "--unified=1"] ["diff" "--numstat"]
                          ["diff" "--raw"] ["diff" "--stat"]
                          ["diff" "--shortstat"]
                          ["diff" "--patch-with-raw"]
                          ["diff" "--patch-with-stat"]
                          ["diff" "--raw" "--abbrev=12"]
                          ["diff" "--raw" "-z"]
                          ["diff" "--name-status" "-z"]
                          ["diff" "--name-only" "-z"]
                          ["diff" "-R"]
                          ["diff" "--full-index"] ["diff" "--stat" "-p"]
                          ["diff" "--color=never"]
                          ["diff" "--color=always"]]]
              (let [native (apply process root args)
                    ours (run args)]
                (is (= (:exit native) (:exit ours)) args)
                (is (= (:output native) (:stdout ours)) args))))
          (testing "quiet and exit-code have Git's distinct output contracts"
            (doseq [args [["diff" "--quiet"] ["diff" "--exit-code"]]]
              (let [native (apply process root args)
                    ours (run args)]
                (is (= (:exit native) (:exit ours)) args)
                (is (= (:output native) (:stdout ours)) args))))

          (is (zero? (:exit (process root "add" "story.txt"))))
          (is (zero? (:exit (run ["add" "story.txt"]))))
          (testing "cached patches match Git"
            (is (= (:output (process root "diff" "--cached"))
                   (:stdout (run ["diff" "--cached"])))))

          (is (zero? (:exit (process root "commit" "-q" "-m" "changed"))))
          (is (zero? (:exit (run ["commit" "-m" "changed"]))))
          (spit story "two   \nsame\nend\n")
          (repo/write! conn "story.txt" (.getBytes "two   \nsame\nend\n" "UTF-8"))
          (testing "whitespace comparison modes match Git"
            (doseq [args [["diff" "-w"] ["diff" "-b"]
                          ["diff" "--ignore-space-at-eol"]
                          ["diff" "--check"]]]
              (is (= (:output (apply process root args))
                     (:stdout (run args))) args)))
          (spit story "two\nsame\nend\n")
          (is (.setExecutable story true false))
          (repo/write! conn "story.txt" (.getBytes "two\nsame\nend\n" "UTF-8")
                       {:mode 33261})
          (testing "mode-only worktree and staged patches match Git"
            (is (= (:output (process root "diff"))
                   (:stdout (run ["diff"]))))
            (is (= (:output (process root "diff" "--raw"))
                   (:stdout (run ["diff" "--raw"]))))
            (is (zero? (:exit (process root "add" "story.txt"))))
            (is (zero? (:exit (run ["add" "story.txt"]))))
            (is (= (:output (process root "diff" "--cached"))
                   (:stdout (run ["diff" "--cached"])))))

          (is (zero? (:exit (process root "commit" "-q" "-m" "mode"))))
          (is (zero? (:exit (run ["commit" "-m" "mode"]))))
          (let [binary (.toFile (.resolve root "data.bin"))
                payload (byte-array (map unchecked-byte (range 256)))]
            (with-open [out (java.io.FileOutputStream. binary)]
              (.write out payload))
            (repo/write! conn "data.bin" payload
                         {:chunk-threshold 1
                          :chunk-min-size 32 :chunk-size 64
                          :chunk-max-size 128})
            (is (zero? (:exit (process root "add" "data.bin"))))
            (is (zero? (:exit (run ["add" "data.bin"]))))
            (testing "added binary headers and numeric summaries match Git"
              (doseq [args [["diff" "--cached"]
                            ["diff" "--cached" "--numstat"]]]
                (is (= (:output (apply process root args))
                       (:stdout (run args))) args)))
            (testing "native git apply accepts Geschichte literal binary patches"
              (let [apply-root (Files/createTempDirectory
                                "geschichte-binary-apply-"
                                (make-array FileAttribute 0))]
                (try
                  (is (zero? (:exit (process apply-root "init" "-q"))))
                  (let [patch (with-redefs
                               [repo/read-entry
                                (fn [& _]
                                  (throw (ex-info
                                          "binary diff materialized an entry"
                                          {})))]
                                (:stdout (run ["diff" "--cached" "--binary"])))
                        applied (process-input apply-root patch "apply" "-")]
                    (is (zero? (:exit applied)) applied)
                    (when (zero? (:exit applied))
                      (is (= (seq payload)
                             (seq (Files/readAllBytes
                                   (.resolve apply-root "data.bin")))))))
                  (finally (delete-tree! apply-root))))))

          (is (zero? (:exit (process root "commit" "-q" "-m" "binary"))))
          (is (zero? (:exit (run ["commit" "-m" "binary"]))))
          (is (zero? (:exit (process root "mv" "story.txt" "renamed.txt"))))
          (is (zero? (:exit (run ["mv" "story.txt" "renamed.txt"]))))
          (testing "exact renames are planned from content identity"
            (doseq [args [["diff" "--cached"]
                          ["diff" "--cached" "--name-status"]
                          ["diff" "--cached" "--raw"]]]
              (is (= (:output (apply process root args))
                     (:stdout (run args))) args)))

          (is (zero? (:exit (process root "commit" "-q" "-m" "rename"))))
          (is (zero? (:exit (run ["commit" "-m" "rename"]))))
          (is (zero? (:exit (process root "mv" "renamed.txt" "similar.txt"))))
          (is (zero? (:exit (run ["mv" "renamed.txt" "similar.txt"]))))
          (spit (.toFile (.resolve root "similar.txt")) "changed\nsame\nend\n")
          (repo/write! conn "similar.txt"
                       (.getBytes "changed\nsame\nend\n" "UTF-8") {:mode 33261})
          (is (zero? (:exit (process root "add" "similar.txt"))))
          (is (zero? (:exit (run ["add" "similar.txt"]))))
          (testing "bounded span-hash similarity matches Git rename scoring"
            (doseq [args [["diff" "--cached" "--name-status"]
                          ["diff" "--cached"]
                          ["diff" "--cached" "--name-status" "-M90%"]
                          ["diff" "--cached" "--name-status"
                           "--find-renames=90%"]
                          ["diff" "--cached" "--name-status" "--no-renames"]]]
              (is (= (:output (apply process root args))
                     (:stdout (run args))) args)))
          (finally
            (d/release conn)
            (d/delete-database cfg)
            (delete-tree! root)))))))

(deftest physical-projection-status-oracle
  (if-not (git-available?)
    (is false "Native Git is required for differential oracle tests")
    (let [git-root (Files/createTempDirectory
                    "geschichte-native-worktree-" (make-array FileAttribute 0))
          ges-root (Files/createTempDirectory
                    "geschichte-physical-worktree-" (make-array FileAttribute 0))
          ges #(cli/run (into ["-C" (str ges-root)] %))]
      (try
        (is (zero? (:exit (process git-root "init" "-q" "-b" "main"))))
        (is (zero? (:exit (ges ["init" "-q" "-b" "main"]))))
        (doseq [root [git-root ges-root]]
          (spit (.toFile (.resolve root "tracked.txt")) "one\n")
          (spit (.toFile (.resolve root "ignored.log")) "ignored\n")
          (spit (.toFile (.resolve root ".gitignore")) "*.log\n"))
        (testing "porcelain status and ignore semantics agree"
          (is (= (:output (process git-root "status" "--short"))
                 (:stdout (ges ["status" "--short"])))))
        (doseq [root [git-root ges-root]]
          (Files/createDirectories (.resolve root "src/nested")
                                   (make-array FileAttribute 0))
          (spit (.toFile (.resolve root "src/nested/core.clj"))
                "(def value 1)\n"))
        (is (zero? (:exit (process git-root "add" "-A"))))
        (is (zero? (:exit (ges ["add" "-A"]))))
        (is (zero? (:exit (process git-root "-c" "user.name=Ada"
                                   "-c" "user.email=ada@example.test"
                                   "commit" "-q" "-m" "initial"))))
        (is (zero? (:exit (ges ["-c" "user.name=Ada"
                                "-c" "user.email=ada@example.test"
                                "commit" "-q" "-m" "initial"]))))
        (doseq [root [git-root ges-root]]
          (spit (.toFile (.resolve root "tracked.txt")) "two\n")
          (spit (.toFile (.resolve root "src/nested/core.clj"))
                "(def value 2)\n"))
        (testing "rescanned changes preserve Git's stable read surface"
          (is (= (:output (process git-root "status" "--short"))
                 (:stdout (ges ["status" "--short"]))))
          (is (= (:output (process git-root "diff" "--name-status"))
                 (:stdout (ges ["diff" "--name-status"]))))
          (is (= (:output (process git-root "-C" "src/nested" "diff"
                                   "--name-status" "--" "core.clj"))
                 (:stdout (ges ["-C" "src/nested" "diff"
                                "--name-status" "--" "core.clj"]))))
          (is (= (:output (process git-root "-C" "src/nested" "diff"
                                   "--name-status" "--" ":(top)*"
                                   ":(top,exclude)tracked.txt"))
                 (:stdout (ges ["-C" "src/nested" "diff"
                                "--name-status" "--" ":(top)*"
                                ":(top,exclude)tracked.txt"])))))
        (finally
          (delete-tree! git-root)
          (delete-tree! ges-root))))))

(deftest historical-snapshot-diff-and-presentation-oracle
  (is (git-available?) "Native Git is required for differential oracle tests")
  (when (git-available?)
    (doseq [[kind options] [[:line-delta {}]
                            [:full {:original "before\u0000" :text "binary\u0000historical" :tip-text "binary\u0000tip"}]
                            [:line-delta {:tip-text (.replace (apply str (map #(str "unchanged line " % " padding\n") (range 300))) "line 200" "changed line 200")}]
                            [:full {:original "base" :text "text with spaces\n" :tip-path "old.txt" :tip-text "text  with  spaces\n"}]]]
      (fixture/with-archive
        kind options
        (fn [{:keys [conn c1 text tip-path tip-text]}]
          (let [root (Files/createTempDirectory "geschichte-historical-oracle-" (make-array FileAttribute 0))
                run #(command/execute {:conn conn :root "/project" :config (atom {}) :repo-relative identity} %)]
            (try
              (is (= text (bytes/decode-utf8-strict (repo/read-entry conn (get (repo/tree-at conn c1) "old.txt") c1))))
              (process root "init" "-q" "-b" "main")
              (process root "config" "user.name" "Fixture")
              (process root "config" "user.email" "fixture@example.test")
              (spit (.toFile (.resolve root "base.txt")) "base\n")
              (spit (.toFile (.resolve root "old.txt")) text)
              (process root "add" ".")
              (process root "commit" "-qm" "archive")
              (process root "branch" "archive")
              (Files/delete (.resolve root "old.txt"))
              (spit (.toFile (.resolve root tip-path)) tip-text)
              (process root "add" "-A")
              (process root "commit" "-qm" "tip")
              (doseq [options [["--no-renames"] ["--no-renames" "-R"] ["--no-renames" "--raw"]
                               ["--name-only"] ["--name-status"] ["--numstat"]
                               ["--quiet"] ["--no-renames" "--binary" "--full-index"] ["--name-only" "-w"] ["-M"]]]
                (let [argv (into ["diff"] (concat options ["archive" "main"]))
                      expected (apply process root argv)
                      actual (run argv)]
                  (is (= (:exit expected) (:exit actual)) (pr-str argv))
                  (if (and (some #{"--binary"} options) (str/includes? text "\u0000"))
                    ;; zlib streams differ across native Git/JDK versions. Prove
                    ;; the binary patch reconstructs the historical bytes.
                    (do
                      (is (zero? (:exit (process-input root (:stdout actual) "apply" "--reverse"))))
                      (is (= text (slurp (.toFile (.resolve root "old.txt")))))
                      (process root "reset" "--hard" "main"))
                    ;; Native Git appends heuristic function context to hunk
                    ;; headers; this command subset does not implement it.
                    (let [normalize #(str/replace % #"(?m)^(@@.*?@@)[^\n]*" "$1")]
                      (is (= (normalize (:output expected)) (normalize (:stdout actual))) (pr-str argv))))))
              (is (zero? (:exit (run ["show" "archive"]))))
              (is (zero? (:exit (run ["log" "-p" "archive"]))))
              (is (zero? (:exit (run ["log" "-S" "changed line 150" "archive"]))))
              (with-redefs [repo/read-entry (fn [& _] (throw (ex-info "unexpected payload read" {})))
                            content/consume-by-id! (fn [& _] (throw (ex-info "unexpected streaming read" {})))]
                (doseq [options [["--no-renames" "--quiet"] ["--no-renames" "--name-only"]
                                 ["--no-renames" "--name-status"]]]
                  (is (#{0 1} (:exit (run (into ["diff"] (concat options ["archive" "main"]))))))))
              (finally (delete-tree! root)))))))))

(def ^:private identity-options
  ["-c" "user.name=Ada" "-c" "user.email=ada@example.test"])

(defn- write-files! [roots files]
  (doseq [root roots, [path text] files]
    (let [file (.toFile (.resolve ^Path root ^String path))]
      (if text
        (do (.mkdirs (.getParentFile file)) (spit file text))
        (.delete file)))))

(defn- read-files [^Path root]
  (into (sorted-map)
        (keep (fn [^java.io.File file]
                (let [path (str (.relativize root (.toPath file)))]
                  (when (and (.isFile file)
                             (not (re-find #"^\.(git|geschichte)/" path)))
                    [path (slurp file)]))))
        (file-seq (.toFile root))))

(defn- with-both
  "Call `f` with a function that runs the same arguments with Git and `ges`,
  expects the same standard output and exit code, and returns them."
  [f]
  (is (git-available?) "Native Git is required for differential oracle tests")
  (when (git-available?)
    (let [[git-root ges-root :as roots]
          (vec (repeatedly 2 #(Files/createTempDirectory "geschichte-merge-oracle-"
                                                         (make-array FileAttribute 0))))
          git (fn [args] (-> (apply process-input git-root ""
                                    ;; `merge --continue` opens an editor.
                                    (concat identity-options ["-c" "core.editor=true"] args))
                             (select-keys [:exit :output])))
          ges (fn [args] (let [{:keys [exit stdout]}
                               (cli/run (vec (concat ["-C" (str ges-root)] identity-options args)))]
                           {:exit exit :output stdout}))]
      (try
        (git ["init" "-q" "-b" "main"])
        (ges ["init" "-q" "-b" "main"])
        (f {:roots roots
            :both (fn [& args]
                    (let [expected (git args)]
                      (is (= expected (ges args)) (str/join " " args))
                      expected))
            ;; What Git and `ges` say differs, as commit IDs do.
            :quietly (fn [& args]
                       (let [expected (:exit (git args))]
                         (is (= expected (:exit (ges args))) (str/join " " args))
                         expected))
            :same-files (fn [] (is (= (read-files git-root) (read-files ges-root))))})
        (finally (run! delete-tree! roots))))))

(defn- diverge!
  "Commit `base` on main, `theirs` on feature and `ours` on main again."
  [{:keys [roots quietly]} base ours theirs]
  (letfn [(commit! [files message]
            (write-files! roots files)
            (quietly "add" "-A")
            (quietly "commit" "-q" "-m" message))]
    (commit! base "base")
    (quietly "checkout" "-q" "-b" "feature")
    (commit! theirs "theirs")
    (quietly "checkout" "-q" "main")
    (commit! ours "ours")))

(deftest conflicted-merge-oracle
  (with-both
    (fn [{:keys [both quietly same-files roots] :as run}]
      (diverge! run
                {"f" "a\nold\nc\n" "gone-ours" "x\n" "gone-theirs" "x\n" "keep" "k\n"
                 "both-ends" "1\n2\n3\n4\n5\n6\n7\n"}
                {"f" "a\nOURS\nc\n" "gone-ours" nil "gone-theirs" "y\n" "added" "same\none\n"
                 "dir" "file\n" "both-ends" "one\n2\n3\n4\n5\n6\n7\n"}
                {"f" "a\nTHEIRS\nc\n" "gone-ours" "z\n" "gone-theirs" nil "added" "same\ntwo\n"
                 "dir/x" "in\n" "both-ends" "1\n2\n3\n4\n5\n6\nseven\n" "new" "new\n"})
      (let [merged (both "merge" "feature")
            state (fn []
                    (same-files)
                    (both "status" "--porcelain")
                    (both "ls-files")
                    (both "ls-files" "-s")
                    (both "ls-files" "-u")
                    (both "diff" "--name-only")
                    (both "diff" "--name-status")
                    (both "diff" "--name-only" "--diff-filter=U")
                    (both "diff" "HEAD" "--name-status")
                    (both "diff" "--no-renames" "--cached" "--name-status")
                    (both "diff" "--check"))]
        (is (= 1 (:exit merged)))
        (is (str/includes? (:output merged) "CONFLICT (add/add)"))
        (is (str/includes? (:output merged) "CONFLICT (file/directory)"))
        (state)
        (testing "nothing goes on without a decision"
          (both "commit" "-m" "too early")
          (both "merge" "--continue")
          (both "merge" "feature")
          (both "checkout" "feature")
          (both "restore" "f")
          (both "checkout" "--" "f")
          (both "stash")
          (both "checkout" "--ours" "gone-ours")
          (quietly "checkout" "--ours" "--theirs" "keep")
          (both "checkout" "--ours" "--theirs" "f")
          (both "checkout" "--ours")
          (state))
        (testing "either side can be taken and is still open"
          (both "checkout" "--theirs" "--" "f")
          (state)
          (both "checkout" "--ours" "f")
          (state))
        (testing "a decision is an add, rm or reset"
          (write-files! roots {"f" "a\nBOTH\nc\n"})
          (both "add" "f")
          (both "rm" "gone-ours")
          (state)
          (both "add" "gone-theirs" "added")
          (quietly "reset" "-q" "--" "dir~HEAD")
          (state)
          (both "merge" "--continue" "now")
          (quietly "merge" "--continue"))
        (both "status" "--porcelain")
        (both "log" "--format=%s" "-1")
        (is (= "2\n" (:output (both "rev-list" "--count" "--max-count=2" "HEAD"))))
        (both "merge-base" "--is-ancestor" "feature" "HEAD")
        (both "merge" "--continue")
        (both "merge" "--abort")
        (both "ls-files" "-s")
        (same-files)))))

(deftest aborted-merge-oracle
  (with-both
    (fn [{:keys [both quietly same-files roots] :as run}]
      (diverge! run
                {"f" "old\n" "g" "g\n" "keep" "k\n" "dropped" "d\n"}
                {"f" "OURS\n" "dropped" nil}
                {"f" "THEIRS\n" "g" "G\n" "dropped" "D\n" "new" "new\n"})
      (both "merge" "feature")
      (write-files! roots {"keep" "changed\n" "untracked" "u\n" "f" "half done\n"})
      (both "merge" "--abort")
      (same-files)
      (is (= " M keep\n?? untracked\n" (:output (both "status" "--porcelain"))))
      (both "restore" "keep")
      (write-files! roots {"untracked" nil})
      (testing "content that is nowhere else is not thrown away"
        (both "merge" "feature")
        (write-files! roots {"new" "mine\n"})
        (both "merge" "--abort")
        (same-files)
        (both "status" "--porcelain")
        (quietly "reset" "-q" "--hard")
        (both "status" "--porcelain")
        (both "merge" "--abort"))
      (testing "a merge without conflicts can be aborted as well"
        (both "rm" "-q" "f")
        (quietly "commit" "-q" "-m" "no f")
        (quietly "checkout" "-q" "-b" "other")
        (write-files! roots {"other" "o\n"})
        (quietly "add" "-A")
        (quietly "commit" "-q" "-m" "other")
        (quietly "checkout" "-q" "main")
        (write-files! roots {"main" "m\n"})
        (quietly "add" "-A")
        (quietly "commit" "-q" "-m" "main")
        (quietly "merge" "--no-commit" "other")
        (both "status" "--porcelain")
        (quietly "merge" "other")
        (both "merge" "--abort")
        (both "status" "--porcelain")
        (same-files))
      (testing "commit concludes it with the message of the merge"
        (quietly "merge" "--no-commit" "-m" "Take other" "other")
        (quietly "commit" "--no-edit")
        (is (= "Take other\n" (:output (both "log" "--format=%s" "-1"))))
        (both "status" "--porcelain")))))

(deftest merge-next-to-local-changes-oracle
  (doseq [fast-forward? [false true]]
    (with-both
      (fn [{:keys [both quietly same-files roots] :as run}]
        (let [reset! (fn []
                       (quietly "reset" "-q" "--hard")
                       (quietly "clean" "-f" "-d"))
              state (fn []
                      (both "status" "--porcelain" "-uall")
                      (both "ls-files" "-s")
                      (same-files))
              refused (fn [changes]
                        (write-files! roots changes)
                        (is (= (if fast-forward? 1 2) (quietly "merge" "feature")) (pr-str changes))
                        (state)
                        (reset!))]
          (diverge! run
                    {"f" "f\n" "gone" "g\n" "keep" "k\n"}
                    {"ours" "o\n"}
                    {"f" "F\n" "gone" nil "new" "n\n"})
          (when fast-forward? (quietly "reset" "-q" "--hard" "HEAD~1"))
          (testing "what the merge writes is refused, even with the same content"
            (run! refused [{"f" "mine\n"} {"f" "F\n"} {"gone" "mine\n"} {"new" "mine\n"}
                           {"new" "n\n"} {"new/below" "mine\n"}
                           {"keep" "mine\n" "f" "mine\n" "new" "mine\n"}]))
          (testing "a fast-forward keeps staged changes, a merge refuses them"
            (write-files! roots {"keep" "staged\n" "added" "a\n"})
            (quietly "add" "-A")
            (is (= (if fast-forward? 0 2) (quietly "merge" "feature")))
            (state)
            (reset!)
            (when fast-forward? (quietly "reset" "-q" "--hard" "HEAD~1")))
          (testing "other changes and missing files are not in the way"
            (write-files! roots {"keep" "mine\n" "other" "u\n" "f" nil})
            (is (= 0 (quietly "merge" "feature")))
            (state)
            (is (= " M keep\n?? other\n" (:output (both "status" "--porcelain"))))))))))

(deftest checkout-next-to-local-changes-oracle
  (with-both
    (fn [{:keys [both quietly same-files roots] :as run}]
      (diverge! run
                {"f" "f\n" "gone" "g\n" "keep" "k\n"}
                {"ours" "o\n"}
                {"f" "F\n" "gone" nil "new" "n\n"})
      (let [state (fn []
                    (both "status" "--porcelain" "-uall")
                    (both "ls-files" "-s")
                    (both "symbolic-ref" "HEAD")
                    (both "for-each-ref" "--format=%(refname)")
                    (same-files))]
        (testing "what the checkout writes is refused"
          (doseq [changes [{"f" "mine\n"} {"gone" "mine\n"} {"new" "n\n"} {"ours" "mine\n"}]
                  args [["checkout" "feature"] ["switch" "feature"]
                        ["checkout" "-b" "another" "feature"]]]
            (write-files! roots changes)
            (is (= 1 (apply quietly args)) (pr-str changes args))
            (state)
            (quietly "reset" "-q" "--hard")
            (quietly "clean" "-f" "-d")))
        (testing "other changes are taken along and back"
          (write-files! roots {"keep" "mine\n" "added" "a\n" "f" nil})
          (quietly "add" "added")
          (write-files! roots {"other" "u\n"})
          (doseq [branch ["feature" "feature" "main"]]
            (is (= 0 (quietly "checkout" branch)))
            (state)))
        (testing "a new branch at HEAD keeps everything"
          (write-files! roots {"f" "mine\n"})
          (is (= 0 (quietly "checkout" "-b" "topic")))
          (state))
        (testing "a pending merge is not dropped"
          (quietly "reset" "-q" "--hard")
          (quietly "merge" "--no-commit" "feature")
          (is (= 128 (quietly "switch" "main")))
          (state)
          (both "merge" "--abort")
          (state))))))

(deftest unsupported-merge-control-changes-nothing
  (with-both
    (fn [{:keys [both same-files] :as run}]
      (diverge! run {"f" "old\n"} {"f" "OURS\n"} {"f" "THEIRS\n"})
      (both "merge" "feature")
      (let [ges #(cli/run (into ["-C" (str (second (:roots run)))] %))]
        (doseq [args [["merge" "--quit"] ["merge" "--squash" "feature"]
                      ["checkout" "--merge" "f"] ["restore" "--ours" "f"]
                      ["ls-files" "--unmerge"]]]
          (is (= 129 (:exit (ges args))) (str/join " " args))))
      (same-files)
      (both "status" "--porcelain"))))

(deftest file-modes-merge-like-content
  (with-both
    (fn [{:keys [roots both quietly same-files] :as run}]
      (let [executable! (fn [path]
                          (doseq [root roots]
                            (.setExecutable (.toFile (.resolve ^Path root ^String path)) true)))]
        (write-files! roots {"f" "a\nb\nc\n" "g" "g\n" "binary" "\u0000"})
        (quietly "add" "-A")
        (quietly "commit" "-q" "-m" "base")
        (quietly "checkout" "-q" "-b" "feature")
        (write-files! roots {"f" "a\nb\nC\n" "g" "G\n" "binary" "\u0000theirs"})
        (executable! "binary")
        (quietly "add" "-A")
        (quietly "commit" "-q" "-m" "theirs")
        (quietly "checkout" "-q" "main")
        (write-files! roots {"f" "A\nb\nc\n" "binary" "\u0000ours"})
        (executable! "f")
        (executable! "g")
        (quietly "add" "-A")
        (quietly "commit" "-q" "-m" "ours")
        (is (= 1 (quietly "merge" "feature")))
        (both "ls-files" "-s")
        (both "diff" "--name-status")
        (same-files)))))
