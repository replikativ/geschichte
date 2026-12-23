(ns geschichte.code-python-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.alias :as alias]
            [geschichte.code.python :as python]
            [geschichte.code.tree-sitter :as tree-sitter]
            [geschichte.repo :as repo]))

(defn- ->bytes ^bytes [text] (.getBytes ^String text "UTF-8"))
(defn- read-text [path & lines] ((:read (python/reader)) path (->bytes (str/join "\n" lines))))
(defn- named [file name] (first (filter #(= name (:name %)) (:forms file))))
(defn- uses
  "What a function with these lines uses, in a module that starts with `head`."
  [head & lines]
  (:uses (named (apply read-text "src/app/a.py" (concat head ["def f(x, *args, **options):"] (map #(str "    " %) lines))) "f")))

(deftest the-parser
  (let [root (tree-sitter/parse :python "f('é😀', x)")]
    (is (= ["module" 0 11 false] ((juxt :type :from :to :error?) root)))
    (is (= [["identifier" "function"] ["argument_list" "arguments"]]
           (map (juxt :type :field) (get-in root [:children 0 :children 0 :children]))))
    (is (= {:type "identifier" :from 9 :to 10 :children []}
           (last (get-in root [:children 0 :children 0 :children 1 :children])))
        "Positions are those of a string on the JVM"))
  (is (:error? (tree-sitter/parse :python "def (")))
  (is (= [] (:children (tree-sitter/parse :python ""))))
  (is (= 200 (count (:children (tree-sitter/parse :python (str/join "\n" (range 200)))))))
  (testing "by many threads"
    (is (= (range 1 101) (pmap #(count (:children (tree-sitter/parse :python (str/join "\n" (repeat % "x"))))) (range 1 101)))))
  (is (thrown? Exception (tree-sitter/parse :cobol ""))))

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
    (is (= #{} (meaning "a")))))

(deftest forms-of-a-module
  (let [file (read-text "src/app/jobs.py"
                        "\"\"\"Jobs.\"\"\"" "import os" "LIMIT, other = 3, 4" ""
                        "# About f." "@cached" "def f():" "    pass" ""
                        "# Apart." ""
                        "class Job(Base):" "    \"\"\"A job.\"\"\"" "    size: int = 1" ""
                        "    # Runs it." "    def run(self):" "        self.done = True" ""
                        "    class Inner:" "        deep = 1" ""
                        "if os.name:  # why" "    def g(): pass" "    flag = 1")]
    (is (= [[:module nil "\"\"\"Jobs.\"\"\"\nimport os\n\n# Apart.\n\nif os.name:  # why\n\n    flag = 1"]
            [:variable "LIMIT, other" "LIMIT, other = 3, 4"]
            [:function "f" "# About f.\n@cached\ndef f():\n    pass"]
            [:class "Job" "class Job(Base):\n    \"\"\"A job.\"\"\"\n    size: int = 1"]
            [:method "Job.run" "# Runs it.\n    def run(self):\n        self.done = True"]
            [:class "Job.Inner" "class Inner:\n        deep = 1"]
            [:function "g" "def g(): pass"]]
           (map (juxt :kind :name :text) (:forms file))))
    (is (= [#{"app.jobs" "app.jobs.flag"} #{"app.jobs.LIMIT" "app.jobs.other"} #{"app.jobs.f"}
            #{"app.jobs.Job" "app.jobs.Job.size"} #{"app.jobs.Job.run" "app.jobs.Job.done"}
            #{"app.jobs.Job.Inner" "app.jobs.Job.Inner.deep"} #{"app.jobs.g"}]
           (map :defines (:forms file))))
    (is (= "app.jobs" (:ns file)))
    (is (nil? (:error file))))
  (testing "what a module is called"
    (let [module (fn [opts path] (:ns ((:read (python/reader opts)) path (->bytes ""))))]
      (is (= ["a.b" "a" "tests.t" "app.x" "backend.app.x"]
             [(module nil "src/a/b.py") (module nil "packages/p/src/a/__init__.py") (module nil "tests/t.pyi")
              (module {:roots ["backend"]} "backend/app/x.py") (module nil "backend/app/x.py")]))))
  (testing "what cannot be read (in full)"
    (is (= "Has syntax errors" (:error (read-text "a.py" "def (:" "x = 1"))))
    (is (thrown-with-msg? Exception #"Not UTF-8" ((:read (python/reader)) "a.py" (byte-array [(unchecked-byte 0xff)]))))
    (is (= ["x"] (map :name (rest (:forms (read-text "a.py" "\uFEFFx = 1"))))))))

(deftest names-are-resolved-by-scopes
  (is (= #{"numpy" "numpy.linalg" "numpy.linalg.norm" "app.b.g" "os" "os.path"}
         (uses ["import numpy as np, os.path" "from .b import g as h"] "np.linalg.norm(h)" "os.path")))
  (is (= #{"app.a.LIMIT"} (uses ["LIMIT = 1"] "return LIMIT")))
  (is (= #{} (uses ["LIMIT = 1"] "LIMIT = 2" "return LIMIT, len(x), args, options")))
  (is (= #{} (uses ["a = b = c = d = e = 1"] "for a in x: a" "with x as b: b" "[c for c in x]" "lambda d: d" "(e := 1)" "e")))
  (is (= #{"app.a.a"} (uses ["a = 1"] "global a" "a = 2" "a")))
  (is (= #{"app.a.a"} (uses ["a = 1"] "print(a=1)" "def g(): return a")))
  (is (= #{"other" "other.y"} (uses [] "from other import y" "y")) "Imports in functions")
  (is (= #{"other.gone"} (uses ["from other import *"] "gone(len(x))")))
  (is (= #{"app.a.gone"} (uses ["from other import *" "from more import *"] "gone(len(x))")) "A question for the index")
  (testing "a class body is no scope for its methods"
    (let [file (read-text "a.py" "x = 1" "class C:" "    x = 2" "    y = x" "    def m(self): return x")]
      (is (= [#{"a.C.x"} #{"a.x"}] (map #(:uses (named file %)) ["C" "C.m"]))))))

(deftest objects-are-known-by-what-the-source-says
  (let [head ["from .m import Task, load, tasks"
              "from typing import TypeVar" "T = TypeVar('T', bound='Task')" "class Job:" "    task: Task" "    all: dict[str, Task]"
              "    def __init__(self, t: 'Task'): self.own = t" "    @property" "    def first(self) -> Task: ..."
              "    def make(self): return Task()"
              "def pair() -> tuple[Task, Job]: ..."]
        members (fn [& lines] (into #{} (filter #(re-find #"\.run$" %)) (apply uses head lines)))]
    (doseq [line ["Task().run()" "t = Task(); t.run()" "(x or Task()).run" "Job().task.run" "Job().own.run" "Job().first.run"
                  "Job().make().run" "t, j = pair(); t.run" "t, j = pair(); j.task.run" "with Task() as t: t.run"
                  "for t in Job().all.values(): t.run" "for k, t in Job().all.items(): t.run" "Job().all['a'].run"
                  "[t.run for t in list(Job().all.values())]" "for i, t in enumerate([Task() for y in x]): t.run"
                  "t = Task() if x else None; t.run" "t = None; t = Task(); t.run" "t: 'Task | None' = x; t.run"
                  "t: list[Task] = x; t[0].run" "from typing import Optional; t: Optional[Task] = x; t.run" "t: T = x; t.run"]]
      (is (= #{"app.m.Task.run"} (members line)) line))
    (testing "what another file says"
      (is (= #{"app.m.load().run"} (members "load().run()")))
      (is (= #{"app.m.tasks[*].run"} (members "for t in tasks: t.run"))))
    (testing "what is not known"
      (is (= #{} (members "x.run" "y = x; y.run" "t = Task(); t = x; t.run" "x = x.run"  "Job().run" "for k in Job().all: k.run"))))))

(deftest what-a-file-says-for-others
  (let [aliases (fn [path & lines] (into #{} (mapcat :aliases) (:forms (apply read-text path lines))))]
    (is (= #{["app.Task" "app.m.Task"] ["app*" "app.n*"]}
           (aliases "src/app/__init__.py" "from .m import Task" "from . import n" "from .n import *" "import os")))
    (is (= #{["a.C*" "b.B*"] ["a.C.x*" "b.X*"] ["a.C.xs[*]*" "b.X*"] ["a.C.xs[]*" "b.X*"] ["a.f()*" "b.X*"]
             ["a.g()*" "b.X*"] ["a.Y" "b.X"] ["a.y*" "b.X*"]}
           (into #{} (remove (fn [[name]] (re-matches #"a\.[BX]" name)))
                 (aliases "a.py" "from b import B, X" "from contextlib import contextmanager" "from typing import Iterator"
                          "class C(B):" "    x: X" "    def __init__(self): self.xs: list[X] = []"
                          "async def f() -> X: ..." "@contextmanager" "def g() -> Iterator[X]: ..." "Y = X" "y = X()"))))))

(deftest python-in-the-index
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? true}
        _ (d/create-database config)
        conn (d/connect config)
        opts {:readers [code/clojure (python/reader)]}
        commit! (fn [message files]
                  (doseq [[path text] files] (repo/write! conn path (->bytes text)))
                  (repo/stage! conn (keys files))
                  (repo/commit! conn {:message message})
                  (is (= {} (:unreadable (code/index! conn opts)))))
        found (fn [f name] (mapv (juxt :path :line :name) (f conn name opts)))]
    (try
      (repo/init! conn)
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
      (is (= ["f"] (map :name (:affected (code/diff "a.py" (->bytes "def g(): return 1\ndef f(): return g()") (->bytes "def g(): return 2\ndef f(): return g()") opts)))))
      (finally (d/release conn) (d/delete-database config)))))
