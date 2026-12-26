(ns geschichte.ignore-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [geschichte.bytes :as bytes]
            [geschichte.ignore :as ignore]
            [geschichte.repo :as repo]))

(defn- repository [files]
  (let [config {:store {:backend :memory :id (random-uuid)}
                :schema-flexibility :write}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (repo/init! conn)
      (doseq [[path content] files]
        (repo/write! conn path (bytes/utf8 content)))
      {:conn conn :close! #(do (d/release conn) (d/delete-database config))})))

(deftest root-and-nested-ignore-rules
  (let [{:keys [conn close!]}
        (repository {".gitignore" "*.log\ntarget/\n!important.log\n/build\n"
                     "src/.gitignore" "generated/**\n!generated/keep.clj\n"})]
    (try
      (let [rules (ignore/rules conn)]
        (is (ignore/ignored? rules "debug.log"))
        (is (ignore/ignored? rules "nested/debug.log"))
        (is (not (ignore/ignored? rules "important.log")))
        (is (ignore/ignored? rules "target/classes/a.class"))
        (is (ignore/ignored? rules "build/output.js"))
        (is (not (ignore/ignored? rules "nested/build/output.js")))
        (is (ignore/ignored? rules "src/generated/a.clj"))
        (is (not (ignore/ignored? rules "src/generated/keep.clj"))))
      (finally (close!)))))

(deftest rules-answer-as-git-does
  (let [root (str (java.nio.file.Files/createTempDirectory
                   "geschichte-ignore-" (make-array java.nio.file.attribute.FileAttribute 0)))
        patterns [["" ["*.py[cod]" "*.log" "!keep.log" "build/" "/out" "doc/*.html" "a/**/z" "**/deep" "x[!0-9]y"
                       "[]-]q" "\\#hash" "\\!bang" "# note" "trail  " "kept\\ " "w[[:digit:]]" "s[a" "r[z-a]"
                       "q?x" "lit\\*eral" "node_modules" "!node_modules/mine" "cache/*" "!cache/.gitkeep"]]
                  ["sub" ["*.txt" "!/top.txt" "inner/" "a.b"]]]
        paths ["m.pyc" "m.py" "m.pyx" "d/m.pyo" "a.log" "d/keep.log" "build" "build/x" "d/build/x" "out" "out/x" "d/out"
               "doc/a.html" "doc/b/a.html" "a/z" "a/b/c/z" "a/zz" "deep" "q/deep/x" "xay" "x1y" "x/y" "]q" "-q" "aq"
               "#hash" "!bang" "# note" "trail" "kept " "kept" "w3" "wd" "sa" "s[a" "rz" "qax" "q/x" "lit*eral" "litteral"
               "node_modules/mine" "d/node_modules/a/b" "cache/a" "cache/.gitkeep" "cache/b/.gitkeep"
               "sub/a.txt" "sub/top.txt" "sub/d/top.txt" "sub/inner/a" "sub/a.b" "sub/aXb" "a.txt" "inner/a"]]
    (doseq [[directory lines] patterns]
      (io/make-parents (io/file root directory ".gitignore"))
      (spit (io/file root directory ".gitignore") (str/join "\n" lines)))
    (is (zero? (:exit (shell/sh "git" "init" "-q" root))))
    (let [rules (into [] (mapcat (fn [[directory lines]] (ignore/parse directory (str/join "\n" lines)))) patterns)
          theirs (into #{} (str/split-lines
                            (:out (shell/sh "git" "-c" "core.quotePath=false" "check-ignore" "--stdin" :dir root :in (str/join "\n" paths)))))]
      (doseq [path paths]
        (is (= (contains? theirs path) (ignore/ignored? rules path)) path)))))
