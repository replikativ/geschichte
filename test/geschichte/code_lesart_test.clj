(ns geschichte.code-lesart-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.alias :as alias]
            [geschichte.code.lesart :as files]
            [lesart.markdown :as markdown]
            [geschichte.repo :as repo]))

(defn- ->bytes ^bytes [text] (.getBytes ^String text "UTF-8"))
(deftest names-that-stand-for-others
  (let [aliases {"app.Task" ["app.model.Task"] "Job.task*" ["app.Task*"] "Sub*" ["Job*" "Mixin*"]
                 "loop" ["loop.a"] "a" ["b"] "b" ["a"]}
        meaning #(alias/resolve-name aliases #{"Sub.own" "app.model.Task"} %)]
    (is (= #{"app.model.Task"} (meaning "app.Task")))
    (is (= #{"app.Tasks"} (meaning "app.Tasks")))
    (is (= #{"Job.task"} (meaning "Job.task")) "An attribute is not what it holds")
    (is (= #{"app.model.Task.run"} (meaning "Job.task.run")))
    (is (= #{"app.model.Task.run" "Mixin.task.run"} (meaning "Sub.task.run")))
    (is (= #{"Sub.own.x"} (meaning "Sub.own.x")) "It hides that of Job")
    (is (seq (meaning "loop")))
    (is (= #{} (meaning "a"))))
  (is (= #{"app.Kind.A"} (alias/resolve-name {"app*" ["app.Kind*" "app.Other*"] "app.Kind*" ["app.Kind.Kind*"]} #{"app.Kind.A"} "app.Kind.A"))))

(defn- with-repository
  "Calls `f` with a connection and a function to commit files, `{path text}`."
  [f]
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? true}
        _ (d/create-database config)
        conn (d/connect config)]
    (try
      (repo/init! conn)
      (f conn (fn [message files]
                (doseq [[path text] files] (repo/write! conn path (->bytes text)))
                (repo/stage! conn (keys files))
                (repo/commit! conn {:message message})))
      (finally (d/release conn) (d/delete-database config)))))

(deftest python-in-the-index
  (with-repository
    (fn [conn commit-files!]
      (let [opts {:readers (into [code/clojure] (files/readers conn {:formats [:python]}))}
            commit! (fn [message files]
                      (commit-files! message files)
                      (is (= {} (:unreadable (code/index! conn opts)))))
            found (fn [f name] (mapv (juxt :path :line :name) (f conn name opts)))]
        (commit! "One" {"src/app/__init__.py" "from .model import Task"
                        "src/app/model.py" "class Base:\n    def stop(self): ...\n\nclass Task(Base):\n    def run(self): ...\n"
                        "src/app/store.py" "from app import Task\n\ndef load() -> list[Task]: ...\n"
                        "tests/test_app.py" "import app\nfrom app.store import load\n\ndef test():\n    for task in load():\n        task.run()\n        task.stop()\n    app.Task().run()\n"
                        "src/core.clj" "(ns core)\n(defn f [] 1)\n(defn g [] (f))"})
        (is (= [["src/app/model.py" 4 "Task"]] (found code/definitions "app.Task") (found code/definitions "app.model.Task")))
        (is (= [["src/app/model.py" 2 "Base.stop"]] (found code/definitions "app.Task.stop")))
        (is (= [["tests/test_app.py" 4 "test"]]
               (found code/uses "app.model.Task.run") (found code/uses "app.Task.run") (found code/uses "app.model.Base.stop")))
        (is (= [["src/app/__init__.py" 1 nil] ["src/app/store.py" 1 nil] ["src/app/store.py" 3 "load"] ["tests/test_app.py" 4 "test"]]
               (found code/uses "app.model.Task") (found code/uses "app.Task")))
        (is (= [["src/core.clj" 3 "g"]] (found code/uses "core/f")))
        (commit! "Two" {"src/app/model.py" "class Task:\n    def run(self): return 1\n    def stop(self): ...\n"})
        (is (= [["src/app/model.py" 3 "Task.stop"]] (found code/definitions "app.Task.stop")))
        (is (= [["tests/test_app.py" 4 "test"]] (found code/uses "app.model.Task.stop")))
        (is (= [] (found code/uses "app.model.Base.stop")) "It is gone, and so is what stood for it")
        (is (= ["One" "Two"] (map :message (code/history @conn "app.model.Task.run"))))
        (is (= ["f"] (map :name (:affected (code/diff "a.py" (->bytes "def g(): return 1\ndef f(): return g()") (->bytes "def g(): return 2\ndef f(): return g()") opts)))))))))

(deftest names-by-the-files-of-the-latest-commit
  (with-repository
    (fn [conn commit!]
      (is (= {} (:modules (:go (files/settings conn)))) "before the first commit")
      (commit! "One" {"go.mod" "module example.org/app\n" "model/task.go" "package model\n\ntype Task struct{}\n\nfunc (t *Task) Run() {}\n"
                      "cmd/main.go" "package main\n\nimport \"example.org/app/model\"\n\nfunc main() {\n\tt := model.Task{}\n\tt.Run()\n}\n"
                      "web/tsconfig.json" "{\"compilerOptions\": {\"paths\": {\"@/*\": [\"./src/*\"]}}}"
                      "web/src/a.ts" "export * from './b';\n" "web/src/b.ts" "export function load() {}\n"
                      "web/src/main.ts" "import { load } from '@/a';\nload();\n"
                      "README.md" "# App\n`model.Task`, [a](web/src/a.ts) and `example.org/app/model.Task.Run()`.\n"})
      (is (= {"" "example.org/app"} (get-in (files/settings conn) [:go :modules])))
      (is (= {} (get-in (files/settings conn {:ref "refs/heads/none"}) [:go :modules])))
      (let [opts {:readers (conj (files/readers conn) (markdown/reader))}
            found (fn [f name] (mapv (juxt :path :name) (f conn name opts)))]
        (is (= {:commits 1 :unreadable {}} (select-keys (code/index! conn opts) [:commits :unreadable])))
        (is (= [["README.md" "App"] ["cmd/main.go" "main"]] (found code/uses "example.org/app/model.Task.Run")))
        (is (= [["model/task.go" "Task.Run"]] (found code/definitions "example.org/app/model.Task.Run")))
        (is (= [["web/src/b.ts" "load"]] (found code/definitions "web/src/a.load")))
        (is (= [["web/src/main.ts" nil]] (found code/uses "web/src/b.load")))
        (is (= [["README.md" "App"]] (found code/uses "web/src/a.ts")) "the file, not a name in its module")
        (is (= [] (found code/uses "web/src/b.ts"))))
      (is (= ["app.Task"] (map #(first (:defines (second (:forms ((:read (first %)) "lib/app.py" (->bytes "class Task: ...\n"))))))
                               [(files/readers conn {:formats [:python] :settings {:python {:roots ["lib"]}}})]))
          "settings can be given"))))

(deftest names-without-end
  (with-repository
    (fn [conn commit!]
      (let [steps ["add" "drop" "start" "wait"]]
        (commit! "Jobs"
                 {"app/job.py" (apply str "class Job:\n    def run(self):\n        pass\n"
                                      (for [step steps] (str "    def " step "(self) -> \"Job\":\n        return self\n")))
                  "app/main.py" "from app.job import Job\n\ndef near():\n    Job().run()\n\ndef far():\n    Job().add().drop().start().run()\n\ndef other():\n    print(1)\n"}))
      (code/index! conn {:readers (files/readers conn {:formats [:python]})})
      (let [using #(set (map :name (code/uses conn %)))
            meanings (#'code/meanings @conn (repo/current-ref conn))]
        (is (= #{"near" "far"} (using "app.job.Job.run")))
        (is (= #{"far"} (using "app.job.Job.drop")))
        (is (= #{"near" "far"} (into #{} (map :name) (code/impact conn "app.job.Job.run"))))
        (is (realized? (:used (doto meanings (#'code/names-for ["app.job.Job.run"]))))
            "There are too many names to try all")))))
