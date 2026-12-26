(ns geschichte.git-work-tree-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [geschichte.git.local :as local]
            [geschichte.git.work-tree :as work-tree]))

(defn- git [root & args]
  (let [{:keys [exit out err]} (apply shell/sh "git" "-c" "user.name=A" "-c" "user.email=a@example.org" (concat args [:dir (str root)]))]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    out))

(defn- write! [root files]
  (doseq [[path text] files]
    (io/make-parents (io/file root path))
    (spit (io/file root path) text)))

(defn- listed [root]
  (let [repository (local/discover root)]
    (work-tree/files root {:tracked (work-tree/tracked repository) :exclusions (work-tree/exclusions repository)})))

(deftest lists-what-git-lists
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "geschichte-work-tree-" (make-array java.nio.file.attribute.FileAttribute 0)))
        theirs #(into (sorted-set) (remove str/blank?)
                      (str/split (git root "ls-files" "-z" "--cached" "--others" "--exclude-standard") #"\u0000"))
        ours #(into (sorted-set) (keys (listed root)))]
    (git root "init" "-q")
    (write! root {"src/a.clj" "a" "src/b/c.clj" "c" "target/kept.clj" "k" "target/x/kept too.clj" "k" "grüße/ä.clj" "ä"
                  ".gitignore" "target/\n*.log\n/top.clj\n" "src/b/.gitignore" "!*.log\ngen*\n"})
    (git root "add" "-f" ".")
    (git root "commit" "-qm" "one")
    (write! root {"target/built.clj" "b" "src/new.clj" "n" "src/a.log" "l" "src/b/a.log" "l" "src/b/gen/x.clj" "g"
                  "top.clj" "t" "src/top.clj" "t" ".hidden/h.clj" "h" "secret/s.clj" "s"
                  ".git/info/exclude" "secret\n"})
    (doseq [version ["2" "3" "4"]]
      (testing (str "index version " version)
        (git root "update-index" "--index-version" version)
        (is (= (theirs) (ours)))))
    (testing "what is gone, a link and a repository inside"
      (io/delete-file (io/file root "src/a.clj"))
      (java.nio.file.Files/createSymbolicLink (.toPath (io/file root "link.clj")) (.toPath (io/file "src/new.clj"))
                                              (make-array java.nio.file.attribute.FileAttribute 0))
      (write! root {"inside/x.clj" "x"})
      (git (io/file root "inside") "init" "-q")
      (is (= (disj (theirs) "src/a.clj" "link.clj" "inside/") (ours))))
    (testing "the stamp tells that a file changed"
      (let [file (io/file root "src/new.clj") before (System/currentTimeMillis)]
        (is (nil? ((listed root) "src/new.clj")) "too early to say")
        (.setLastModified file (- before 5000))
        (let [stamp ((listed root) "src/new.clj")]
          (is (string? stamp))
          (is (= stamp ((listed root) "src/new.clj")))
          (spit file "m")
          (.setLastModified file (- before 4000))
          (is (not= stamp ((listed root) "src/new.clj"))))))))
