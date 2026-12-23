(ns geschichte.code.python
  "Reads Python files for `geschichte.code`.

  Optional. Requires what `geschichte.code.tree-sitter` does.

  Names are written as one imports them, \"package.module.Class.method\". What a
  module is called follows from its path, see `reader`. Its forms are

    :module    \"package.module\", the imports and other statements of a file
    :function  \"package.module.f\", with its decorators and the comment before it
    :class     \"package.module.C\", without its methods
    :method    \"package.module.C.m\"
    :variable  \"package.module.LIMIT\", assigned at the top of the file

  Classes and methods define the attributes they assign, too. A form uses the
  modules, functions, classes, methods, attributes and variables that it names.

  Nothing is run or imported: this follows scopes, imports, annotations and
  assignments. `task.run()` uses \"app.model.Task.run\" if the source says that
  `task` is a Task: by `task: Task`, `task = Task()`, `for task in tasks` with
  `tasks: list[Task]`, or `task = load()` with `def load() -> Task`. Where it says
  so in another file, the use is one of \"app.store.load().run\", and `:aliases`
  there tell what that is (see `geschichte.code.alias`). What is known in no such
  way is left out."
  (:require [clojure.string :as str]
            [geschichte.code.alias :as alias]
            [geschichte.code.tree-sitter :as tree-sitter])
  (:import [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Syntax

(defn- text-of ^String [{:keys [^String text]} {:keys [from to]}] (subs text from to))
(defn- fields [node field] (filter #(= field (:field %)) (:children node)))
(defn- field [node name] (first (fields node name)))
(defn- typed [node type] (filter #(= type (:type %)) (:children node)))
(defn- type? [node & types] (boolean (some #(= % (:type node)) types)))

(defn- definition? [node] (type? node "function_definition" "class_definition"))
(defn- comprehension? [node]
  (type? node "list_comprehension" "set_comprehension" "dictionary_comprehension" "generator_expression"))
(defn- undecorated [node]
  (if (type? node "decorated_definition") (field node "definition") node))

(defn- decorators [file node]
  (when (type? node "decorated_definition")
    (map #(str/trim (subs (text-of file %) 1)) (typed node "decorator"))))

(def ^:private standard-library
  "What calls of these return is not followed."
  (set (str/split "abc argparse array ast asyncio atexit base64 binascii bisect builtins bz2 calendar codecs collections concurrent configparser contextlib contextvars copy csv ctypes dataclasses datetime decimal difflib dis email enum errno faulthandler fcntl fileinput fnmatch fractions ftplib functools gc getpass gettext glob graphlib grp gzip hashlib heapq hmac html http imaplib importlib inspect io ipaddress itertools json keyword linecache locale logging lzma mailbox marshal math mimetypes mmap multiprocessing netrc numbers operator os pathlib pdb pickle pkgutil platform plistlib poplib posixpath pprint profile pstats pty pwd py_compile queue quopri random re readline resource runpy sched secrets select selectors shelve shlex shutil signal site smtplib socket socketserver sqlite3 ssl stat statistics string struct subprocess symtable sys sysconfig syslog tarfile telnetlib tempfile termios textwrap threading time timeit tkinter token tokenize tomllib trace traceback tracemalloc tty types typing typing_extensions unicodedata unittest urllib uuid venv warnings wave weakref webbrowser winreg wsgiref xml xmlrpc zipapp zipfile zipimport zlib zoneinfo __future__" #" ")))

(def ^:private builtins
  "Names that `import *` does not bring in."
  (set (str/split "ArithmeticError AssertionError AttributeError BaseException BaseExceptionGroup BlockingIOError BrokenPipeError BufferError BytesWarning ChildProcessError ConnectionAbortedError ConnectionError ConnectionRefusedError ConnectionResetError DeprecationWarning EOFError Ellipsis EncodingWarning EnvironmentError Exception ExceptionGroup FileExistsError FileNotFoundError FloatingPointError FutureWarning GeneratorExit IOError ImportError ImportWarning IndentationError IndexError InterruptedError IsADirectoryError KeyError KeyboardInterrupt LookupError MemoryError ModuleNotFoundError NameError NotADirectoryError NotImplemented NotImplementedError OSError OverflowError PendingDeprecationWarning PermissionError ProcessLookupError RecursionError ReferenceError ResourceWarning RuntimeError RuntimeWarning StopAsyncIteration StopIteration SyntaxError SyntaxWarning SystemError SystemExit TabError TimeoutError TypeError UnboundLocalError UnicodeDecodeError UnicodeEncodeError UnicodeError UnicodeTranslateError UnicodeWarning UserWarning ValueError Warning ZeroDivisionError __file__ __name__ __doc__ __package__ __path__ __spec__ __import__ abs aiter all anext any ascii bin bool breakpoint bytearray bytes callable chr classmethod compile complex copyright credits delattr dict dir divmod enumerate eval exec exit filter float format frozenset getattr globals hasattr hash help hex id input int isinstance issubclass iter len license list locals map max memoryview min next object oct open ord pow print property quit range repr reversed round set setattr slice sorted staticmethod str sum super tuple type vars zip" #" ")))

(defn- root [name] (first (str/split name #"[.(\[#]" 2)))
(defn- class-like?
  "Whether a name is that of a class by convention."
  [name]
  (boolean (re-matches #"_*[A-Z][A-Za-z0-9]*[a-z][A-Za-z0-9]*|_*[A-Z]" (alias/last-part name))))

;; ---------------------------------------------------------------------------
;; What a scope binds

(defn- targets
  "`[identifier place]` for those that a pattern like `a, (b, *c)` assigns, with
  the place in the value: \"#0\", \"#1#0\"."
  ([node] (targets node ""))
  ([node place]
   (case (:type node)
     "identifier" [[node place]]
     ("pattern_list" "tuple_pattern" "list_pattern" "tuple" "list" "expression_list")
     (mapcat (fn [i child] (targets child (str place "#" i))) (range) (:children node))
     ("as_pattern_target" "parenthesized_expression") (mapcat #(targets % place) (:children node))
     ("list_splat_pattern" "dictionary_splat_pattern")
     (mapcat #(targets % (str place "#rest")) (:children node))
     nil)))

(defn- absolute
  "The module that `from node import …` names."
  [{:keys [package] :as file} node]
  (if (type? node "relative_import")
    (let [level (count (text-of file (first (typed node "import_prefix"))))
          name (some->> (first (typed node "dotted_name")) (text-of file))]
      (when (<= level (count package))
        (str/join "." (cond-> (vec (drop-last (dec level) package)) name (conj name)))))
    (text-of file node)))

(defn- imports
  "What an import names, as `[binds target node]`: the name it binds or nil."
  [file node]
  (let [text #(text-of file %)
        aliased (fn [node] (if (type? node "aliased_import") [(field node "name") (field node "alias")] [node node]))]
    (case (:type node)
      ("import_statement" "future_import_statement")
      (for [imported (fields node "name")
            :let [[name as] (aliased imported)]]
        ;; `import a.b` binds a.
        [(if (identical? name as) (root (text name)) (text as)) (text name) name])
      "import_from_statement"
      (when-let [module (absolute file (field node "module_name"))]
        (cons [nil module (field node "module_name")]
              (for [imported (fields node "name") :let [[name as] (aliased imported)]]
                [(text as) (if (= "" module) (text name) (str module "." (text name))) name])))
      nil)))

(defn- bindings
  "`{name [binding …]}` of what `nodes` bind, in order, without what the scopes
  within them do. A binding has a `:kind`; that of an import a `:target`; that of
  a variable tells where its value comes from (`:how`, `:value`, and `:place` in
  it), and is there from the position `:at`."
  [file nodes]
  (let [text #(text-of file %)
        bind (fn [how value annotation at pattern]
               (for [[node place] (some-> pattern targets)]
                 [(text node) {:kind :variable :how how :value value :annotation annotation :place place :at at}]))
        walk (fn walk [node]
               (let [inner #(mapcat walk (:children node))]
                 (case (:type node)
                   "function_definition" [[(text (field node "name")) {:kind :function :at (:from node)}]]
                   "class_definition" [[(text (field node "name")) {:kind :class :at (:from node)}]]
                   ("import_statement" "import_from_statement")
                   (for [[name target] (imports file node) :when name]
                     [name {:kind :import :at (:from node)
                            :target (if (and (type? node "import_statement") (str/starts-with? target (str name "."))) name target)}])
                   "assignment" (concat (bind :is (field node "right") (field node "type") (:to node) (field node "left")) (inner))
                   "augmented_assignment" (inner)
                   "for_statement" (concat (bind :in (field node "right") nil (:to (field node "right")) (field node "left")) (inner))
                   "named_expression" (concat (bind :is (field node "value") nil (:to node) (field node "name")) (inner))
                   "as_pattern" (concat (bind :is (first (:children node)) nil (:to node) (first (typed node "as_pattern_target"))) (inner))
                   "type_alias_statement" (when-let [name (->> (first (:children node)) (tree-seq :children :children) (filter #(type? % "identifier")) first)]
                                            [[(text name) {:kind :variable :at (:to node)}]])
                   ;; `case name:` and the parts of `case C(x=name)`.
                   "case_pattern" (concat (for [name (typed node "dotted_name") :when (= 1 (count (:children name)))]
                                            [(text name) {:kind :variable :at (:to node)}])
                                          (inner))
                   "global_statement" (map (fn [n] [(text n) {:kind :global}]) (:children node))
                   "nonlocal_statement" (map (fn [n] [(text n) {:kind :nonlocal}]) (:children node))
                   "lambda" nil
                   (when-not (comprehension? node) (inner)))))]
    (update-vals (reduce (fn [names [name binding]] (update names name (fnil conj []) binding)) {} (mapcat walk nodes))
                 (fn [bindings] (vec (sort-by #(:at % 0) bindings))))))

(defn- parameters
  "`[name annotation]` of the parameters of a function or lambda."
  [file node]
  (for [parameter (:children (field node "parameters"))
        :let [splat? (fn [node] (type? node "list_splat_pattern" "dictionary_splat_pattern"))
              name (case (:type parameter)
                     "identifier" parameter
                     ("default_parameter" "typed_default_parameter") (field parameter "name")
                     ("typed_parameter" "list_splat_pattern" "dictionary_splat_pattern")
                     (first (filter #(type? % "identifier") (mapcat #(tree-seq :children :children %) (:children parameter))))
                     nil)]
        :when (type? name "identifier")]
    [(text-of file name) (when-not (some splat? (:children parameter)) (field parameter "type"))]))

;; ---------------------------------------------------------------------------
;; Names

;; A scope is {:kind :module|:class|:function|:comprehension, :name
;; "package.module.C", :names {name [binding …]}}. Scopes are listed from the
;; inner to the outer.

(defn- lookup
  "What `name` is: a map with its `:target`, a name for all files, and `:kind`; or
  for a local one with its `:bindings` and the `:scopes` from its own outwards."
  [{:keys [module star?] :as file} scopes name]
  (loop [[{:keys [kind names] :as scope} & outer :as scopes] scopes inner? true]
    (if-not scope
      (when (and star? (not (builtins name))) {:target (str module "." name) :kind :star})
      (let [[{found :kind :as binding} :as all] (when (or inner? (not= :class kind)) (get names name))]
        (cond
          (nil? found) (recur outer (and inner? (= :comprehension kind)))
          (= :global found) (lookup file (list (last scopes)) name)
          (= :nonlocal found) (recur outer false)
          (:target binding) binding
          (#{:class :module} kind) {:kind found :target (str (:name scope) "." name)}
          :else {:local? true :bindings all :scopes scopes})))))

;; What a value is, is told by a map from suffixes to names: {"" "app.Task"} is a
;; Task, {"[*]" "app.Task", "[]" "app.Task"} a list of them. The suffixes are those
;; of what one gets from it: "()" by a call, "[]" by a subscript, "[*]" by
;; iterating, "#0" as the first when it is taken apart, and ".pop()".

(defn- part [type suffix]
  (not-empty
   (merge (when-let [name (get type "")] {"" (str name suffix)})
          (into {} (for [[key name] type :when (and (not= "" key) (str/starts-with? key suffix))]
                     [(subs key (count suffix)) name])))))

(defn- within [suffixes type]
  (not-empty (into {} (for [suffix suffixes [key name] type] [(str suffix key) name]))))

(def ^:private items ["[*]" "[]"])
(def ^:private lookups ["[]" ".get()" ".pop()" ".setdefault()" ".values()[*]" ".items()[*]#1"])

(declare annotated)

(defn- only
  "The one thing that is known of several, if they do not differ."
  [types]
  (let [types (distinct (remove nil? types))] (when (= 1 (count types)) (first types))))

(defn- generic [file scopes outer inner]
  (let [of #(annotated file scopes %)]
    (case (alias/last-part (str/replace (text-of file outer) #"\s" ""))
      ("Optional" "Annotated" "Final" "ClassVar" "Required" "NotRequired" "ReadOnly" "InitVar" "type" "Type"
                  "AbstractContextManager" "AbstractAsyncContextManager" "ContextManager" "AsyncContextManager")
      (of (first inner))
      ("Awaitable" "Coroutine") (of (last inner))
      "Union" (only (map of inner))
      ("tuple" "Tuple") (if (or (type? (last inner) "ellipsis") (= "..." (some->> (last inner) (text-of file))))
                          (within items (of (first inner)))
                          (into {} (mapcat (fn [i node] (within [(str "#" i)] (of node))) (range) inner)))
      ("list" "List" "Sequence" "MutableSequence" "Iterable" "Iterator" "Collection" "set" "Set" "frozenset"
              "FrozenSet" "MutableSet" "AbstractSet" "deque" "Deque" "Generator" "AsyncIterator" "AsyncIterable" "AsyncGenerator")
      (within items (of (first inner)))
      ("dict" "Dict" "Mapping" "MutableMapping" "defaultdict" "DefaultDict" "OrderedDict")
      (within lookups (of (second inner)))
      "Callable" (within ["()"] (of (second inner)))
      "Literal" nil
      (of outer))))

(defn- quoted
  "The file and syntax of an annotation in quotes."
  [file node]
  (when (= 3 (count (:children node)))
    (let [text (str/trim (text-of file (second (:children node))))]
      (when-let [node (->> (tree-sitter/parse :python text) :children first :children first)]
        [(assoc file :text text) node]))))

(defn- annotated
  "What an annotation says that a value is."
  [file scopes node]
  (case (:type node)
    ("type" "parenthesized_expression") (annotated file scopes (first (:children node)))
    ("identifier" "attribute" "dotted_name")
    (let [[name & more] (str/split (text-of file node) #"\s*\.\s*")
          {:keys [target]} (lookup file scopes name)
          class (some #(when (= :class (:kind %)) (:name %)) scopes)
          full (when target (str/join "." (cons target more)))]
      (cond
        (= "Self" (alias/last-part (or full name))) (when class {"" class})
        (and full (not (re-find #"^typing(_extensions)?\.|^collections\.abc\." full))) {"" full}))
    "string" (when-let [[file node] (quoted file node)] (annotated file scopes node))
    ("binary_operator" "union_type") (only (map #(annotated file scopes %) (:children node)))
    "generic_type" (generic file scopes (first (:children node)) (:children (second (:children node))))
    "subscript" (let [[outer & inner] (:children node)]
                  (generic file scopes outer (if (type? (first inner) "tuple") (:children (first inner)) inner)))
    nil))

(declare type-of)

(defn- binding-type [file scopes {:keys [how value annotation place type]}]
  (cond
    type type
    annotation (annotated file scopes annotation)
    value (let [type (type-of file scopes value)
                type (if (= :in how) (part type "[*]") type)]
            (if (= "" place) type (part type place)))))

(defn- untold?
  "Whether a binding says no more than `x = None`."
  [{:keys [value annotation]}]
  (and (nil? annotation) (type? value "none")))

(defn- local-type
  "What a local variable is at a position: what was last assigned before it."
  [file {:keys [bindings scopes]} at]
  (let [at (long at)
        ;; How many come before. There may be thousands, so not one by one.
        before (loop [low 0 high (count bindings)]
                 (if (= low high)
                   low
                   (let [middle (quot (+ low high) 2)]
                     (if (<= (long (:at (nth bindings middle) 0)) at) (recur (inc middle) high) (recur low middle)))))
        binding (or (some #(when-not (untold? %) %) (rseq (subvec bindings 0 before)))
                    (some #(when-not (untold? %) %) bindings))]
    (when binding (binding-type file (if (:outside? binding) (rest scopes) scopes) binding))))

(defn- comprehension-scope [file node]
  {:kind :comprehension
   :names (reduce (fn [names [name binding]] (update names name (fnil conj []) binding)) {}
                  (mapcat (fn [clause first?]
                            (for [[target place] (some-> (field clause "left") targets)]
                              [(text-of file target) {:kind :variable :how :in :value (field clause "right") :place place :outside? first?}]))
                          (typed node "for_in_clause") (cons true (repeat false))))})

(defn- called
  "What a call of something returns."
  [{:keys [classes]} type]
  (let [name (get type "")]
    (cond-> (part type "()")
      name (dissoc "")
      (and name (or (contains? classes name) (class-like? name))) (assoc "" name)
      (and name (not (contains? classes name)) (not (class-like? name)) (not (standard-library (root name))))
      (assoc "" (str name "()")))))

(defn- type-of
  "What the value of an expression is, nil if the file does not tell."
  [{:keys [depth bases] :as file} scopes node]
  ;; A variable may be assigned something that is made of itself.
  (when (< (long (or depth 0)) 12)
    (let [file (assoc file :depth (inc (long (or depth 0))))
          of #(type-of file scopes %)]
      (case (:type node)
        "identifier" (let [{:keys [target local?] :as found} (lookup file scopes (text-of file node))]
                       (cond target {"" target}
                             local? (local-type file found (:from node))))
        "attribute" (part (of (field node "object")) (str "." (text-of file (field node "attribute"))))
        "subscript" (let [type (part (of (field node "value")) "[]")]
                      (cond-> type (some-> (get type "") root standard-library) (-> (dissoc "") not-empty)))
        "call" (let [function (field node "function")
                     arguments (remove #(type? % "keyword_argument" "comment") (:children (field node "arguments")))
                     name (text-of file function)]
                 (if (and (type? function "identifier") (nil? (lookup file scopes name)))
                   (case name
                     "super" (when-let [class (some #(when (= :class (:kind %)) (:name %)) scopes)]
                               (case (count (bases class)) 0 nil 1 {"" (first (bases class))} {"" (str class ".super()")}))
                     "enumerate" (within ["[*]#1"] (part (of (first arguments)) "[*]"))
                     ("list" "tuple" "set" "sorted" "reversed" "iter" "frozenset") (within items (part (of (first arguments)) "[*]"))
                     "next" (part (of (first arguments)) "[*]")
                     nil)
                   (let [type (of function)]
                     (case (get type "")
                       "typing.cast" (annotated file scopes (first arguments))
                       ("typing.TypeVar" "typing_extensions.TypeVar")
                       (let [options (into {} (for [option (typed (field node "arguments") "keyword_argument")]
                                                [(text-of file (field option "name")) (field option "value")]))]
                         (some->> (some options ["bound" "default"]) (annotated file scopes)))
                       ("copy.copy" "copy.deepcopy" "dataclasses.replace") (of (first arguments))
                       (called file type)))))
        ("await" "parenthesized_expression") (when (= 1 (count (:children node))) (of (first (:children node))))
        "named_expression" (of (field node "value"))
        "conditional_expression" (let [[a _ b] (:children node)] (only [(of a) (of b)]))
        "boolean_operator" (let [[a b] (:children node)]
                             (if (str/includes? (text-of file {:from (:to a) :to (:from b)}) "and") (of b) (or (of a) (of b))))
        ("list_comprehension" "set_comprehension" "generator_expression")
        (within items (type-of file (cons (comprehension-scope file node) scopes) (field node "body")))
        nil))))

(defn- function-scope
  "The scope within a function. `class` is the one it is a method of."
  [file node class decorators]
  (let [[[self] :as parameters] (parameters file node)]
    {:kind :function
     :self (when (and class (not (some #{"staticmethod"} decorators))) self)
     :names (reduce (fn [names [name annotation]]
                      (update names name #(into [{:kind :variable :at -1 :annotation annotation :place ""}] %)))
                    (cond-> (bindings file (:children (field node "body")))
                      (and self class (not (some #{"staticmethod"} decorators)))
                      (update self #(into [{:kind :variable :at -1 :type {"" class}}] %)))
                    (if (and class (not (some #{"staticmethod"} decorators))) (rest parameters) parameters))}))

(defn- class-scope [file name node]
  {:kind :class :name name :names (bindings file (:children (field node "body")))})

;; ---------------------------------------------------------------------------
;; References

(declare references)

(defn- pattern-references
  "References in what is assigned to: names are none, but `a.b` and `a[i]` are."
  [file scopes node]
  (case (:type node)
    "identifier" nil
    ("pattern_list" "tuple_pattern" "list_pattern" "list_splat_pattern" "as_pattern_target" "tuple" "list")
    (mapcat #(pattern-references file scopes %) (:children node))
    (references file scopes node)))

(defn- definition-references
  "References in a function, a method of `class`, or a class within others."
  [file scopes node class decorators]
  (let [outer #(mapcat (partial references file scopes) %)
        body (:children (field node "body"))]
    (if (type? node "class_definition")
      (let [name (str (or (some :name scopes) "") "." (text-of file (field node "name")))
            ;; A class in a function has no name for others.
            scope (cond-> (class-scope file name node)
                    (some #(= :function (:kind %)) scopes) (assoc :kind :function))]
        (concat (outer (some-> (field node "superclasses") list))
                (mapcat #(references file (cons scope scopes) %) body)))
      (concat
       (mapcat (fn [parameter] (outer (concat (fields parameter "type") (fields parameter "value"))))
               (:children (field node "parameters")))
       (outer (some-> (field node "return_type") list))
       (let [scopes (cons (function-scope file node class decorators) scopes)]
         (mapcat #(references file scopes %) body))))))

(defn- references
  "`[name node]` for what the syntax `node` refers to."
  [file scopes node]
  (let [inner (fn [nodes] (mapcat #(references file scopes %) nodes))
        but (fn [name] (remove #(= name (:field %)) (:children node)))]
    (case (:type node)
      "identifier" (when-let [target (:target (lookup file scopes (text-of file node)))] [[target node]])
      "dotted_name" (let [[head & more] (:children node)]
                      (when-let [target (:target (lookup file scopes (text-of file head)))]
                        (reductions (fn [[name] n] [(str name "." (text-of file n)) n]) [target head] more)))
      "attribute" (let [object (field node "object") name (field node "attribute")]
                    (concat (references file scopes object)
                            (when-let [name* (get (part (type-of file scopes object) (str "." (text-of file name))) "")]
                              [[name* name]])))
      ("import_statement" "import_from_statement") (map (fn [[_ target node]] [target node]) (imports file node))
      "future_import_statement" nil
      "decorated_definition" (concat (inner (typed node "decorator")) (inner [(field node "definition")]))
      ("function_definition" "class_definition") (definition-references file scopes node nil nil)
      "lambda" (let [scope {:kind :function
                            :names (into {} (for [[name] (parameters file node)] [name [{:kind :variable :at -1}]]))}]
                 (concat (mapcat #(inner (fields % "value")) (:children (field node "parameters")))
                         (some->> (field node "body") (references file (cons scope scopes)))))
      ("list_comprehension" "set_comprehension" "dictionary_comprehension" "generator_expression")
      (let [scopes (cons (comprehension-scope file node) scopes)]
        (mapcat #(references file scopes %) (:children node)))
      ("assignment" "augmented_assignment" "for_statement" "for_in_clause")
      (concat (some->> (field node "left") (pattern-references file scopes)) (inner (but "left")))
      "named_expression" (inner (but "name"))
      "as_pattern_target" (mapcat #(pattern-references file scopes %) (:children node))
      "keyword_argument" (inner (fields node "value"))
      "type" (let [child (first (:children node))]
               (if (type? child "string")
                 (when-let [[file quoted] (quoted file child)]
                   (map (fn [[name]] [name child]) (references file scopes quoted)))
                 (inner (:children node))))
      ("global_statement" "nonlocal_statement") nil
      "keyword_pattern" (inner (rest (:children node)))
      "case_pattern" (inner (remove #(and (type? % "dotted_name") (= 1 (count (:children %)))) (:children node)))
      (inner (:children node)))))

;; ---------------------------------------------------------------------------
;; What names stand for

(defn- holding
  "Aliases that tell what the thing called `name` holds."
  [name type]
  (for [[suffix target] type :when (not= (str name suffix) target)]
    [(str name suffix "*") (str target "*")]))

(defn- returned
  "What a function returns, by its annotation or by all its return statements."
  [file scopes node class decorators]
  (let [annotation (field node "return_type")
        type (if annotation
               (annotated file scopes annotation)
               (let [statements (->> (:children (field node "body"))
                                     (mapcat (fn found [node] (cond (definition? node) nil
                                                                    (type? node "return_statement") [node]
                                                                    (type? node "lambda") nil
                                                                    :else (mapcat found (:children node)))))
                                     (keep (comp first :children))
                                     (remove #(type? % "none")))
                     scopes (cons (function-scope file node class decorators) scopes)]
                 (when (seq statements)
                   (let [types (distinct (map #(type-of file scopes %) statements))]
                     (when (= 1 (count types)) (first types))))))]
    (if (some #(re-find #"(^|\.)(async)?contextmanager$" %) decorators) (part type "[*]") type)))

(defn- function-aliases [file scopes name node class decorators]
  (holding (cond-> name
             (not-any? #(re-find #"(^|\.)(cached_)?property$|\.(setter|getter)$" %) decorators) (str "()"))
           (returned file scopes node class decorators)))

(defn- base-names [file scopes node]
  (for [base (:children (field node "superclasses"))
        :when (type? base "identifier" "attribute" "subscript")
        :let [base (get (annotated file scopes (if (type? base "subscript") (first (:children base)) base)) "")]
        :when (and base (not= "abc.ABC" base))]
    base))

(defn- attributes
  "What the methods of a class assign to `self`, by the start of the method that
  does it first: `{start [[name type] …]}`."
  [file scopes own methods]
  (let [assigned (for [{:keys [inner scope start]} methods
                       :let [scopes (cons scope scopes) self (:self scope)]
                       :when self
                       assignment (->> (field inner "body")
                                       (tree-seq (comp seq :children) #(remove definition? (:children %)))
                                       (filter #(type? % "assignment")))
                       :let [left (field assignment "left")]
                       [target place] (if (type? left "pattern_list" "tuple_pattern")
                                        (map-indexed (fn [i node] [node (str "#" i)]) (:children left))
                                        [[left ""]])
                       :when (and (type? target "attribute") (= self (text-of file (field target "object"))))
                       :let [name (text-of file (field target "attribute"))]
                       :when (not (contains? own name))]
                   [name start (binding-type file scopes {:value (field assignment "right") :annotation (field assignment "type") :place place})])]
    (->> (group-by first assigned)
         (map (fn [[name all]] [(second (first all)) [name (first (keep peek all))]]))
         (sort-by (comp first second))
         (reduce (fn [found [start attribute]] (update found start (fnil conj []) attribute)) {}))))

(defn- variable-aliases
  "What a variable at the top of a file or class is."
  [file scopes prefix names]
  (mapcat (fn [name]
            (let [{:keys [kind value annotation] :as binding}
                  (first (remove untold? (get-in (first scopes) [:names name])))]
              (when (= :variable kind)
                (cond
                  ;; Another name for the same thing.
                  (and value (not annotation) (type? value "identifier" "attribute") (= "" (:place binding)))
                  (when-let [target (get (type-of file scopes value) "")] [[(str prefix "." name) target]])
                  ;; Tasks = list[Task]
                  (and value (not annotation) (type? value "subscript" "binary_operator") (annotated file scopes value))
                  (holding (str prefix "." name) (annotated file scopes value))
                  :else (holding (str prefix "." name) (binding-type file scopes binding))))))
          names))

;; ---------------------------------------------------------------------------
;; Forms

(defn- transparent?
  "Whether definitions in it are as if they were not."
  [node]
  (type? node "if_statement" "elif_clause" "else_clause" "try_statement" "except_clause" "finally_clause"
         "with_statement" "block"))

(defn- pieces
  "The definitions among `nodes`, with their `:start`, where the comments before
  them begin, and `:end`."
  [{:keys [^String text] :as file} nodes variables?]
  (let [apart? (fn [from to] (re-find #"\n[ \t]*\r?\n" (subs text from to)))
        own-line? (fn [at] (loop [i (dec (long at))]
                             (or (neg? i) (case (.charAt text i) \newline true (\space \tab) (recur (dec i)) false))))]
    (loop [[node & more] nodes comments nil found []]
      (if-not node
        found
        (let [inner (undecorated node)
              statement (first (:children node))
              names (when variables?
                      (cond (and (type? node "expression_statement") (type? statement "assignment"))
                            (seq (map #(text-of file (first %)) (targets (field statement "left"))))
                            (type? node "type_alias_statement") (keys (bindings file [node]))))
              comments (when (and comments (not (apart? (:to comments) (:from node)))) comments)]
          (cond
            (type? node "comment")
            (recur more (when (own-line? (:from node)) {:from (:from (or comments node)) :to (:to node)}) found)
            (or (definition? inner) names)
            (recur more nil (conj found {:node node :inner inner :names names :decorators (decorators file node)
                                         :start (:from (or comments node)) :end (:to node)}))
            (transparent? node) (recur more nil (into found (pieces file (:children node) false)))
            :else (recur more nil found)))))))

(defn- without
  "The text of a part of the file without `pieces`, and without the blank lines
  that they leave."
  [{:keys [text]} from to pieces]
  (let [[from texts] (reduce (fn [[from texts] {:keys [start end]}]
                               (if (< (long start) (long from)) [from texts] [end (conj texts (subs text from start))]))
                             [from []] pieces)]
    (-> (str/join (conj texts (subs text from to)))
        (str/replace #"[ \t]+(?=\r?\n|\z)" "")
        (str/replace #"(?:\r?\n){2,}" "\n\n")
        str/trim)))

(defn- module-parts
  "The parts of the name of a module and whether it is a package."
  [roots path]
  (let [root (or (->> roots (filter #(str/starts-with? path (str % "/"))) (sort-by count) last)
                 (second (re-find #"^(.*(?:^|/)src)/" path)))
        inside (if root (subs path (inc (count root))) path)
        parts (str/split (str/replace inside #"\.pyi?$" "") #"/")]
    (if (= "__init__" (peek parts)) [(pop parts) true] [parts false])))

(defn- used
  "What to call a thing that a form refers to, nil if that is nothing anyone
  defines. `defined` are the names of the file, `open?` those of its classes that
  extend several, and the module."
  [aliases defined open? name]
  (let [names (alias/resolve-name aliases defined name)
        name (if (= 1 (count names)) (first names) name)
        marks (count (re-seq #"[(\[#]" name))]
    (when-not (or (< 3 marks) (and (pos? marks) (standard-library (root name))))
      (if (defined name)
        name
        ;; It is in something of this file that says nothing of it.
        (let [holder (loop [i (dec (count name))]
                       (when (pos? i)
                         (if (and (<= 0 (.indexOf ".([#" (int (.charAt ^String name i)))) (defined (subs name 0 i)))
                           (subs name 0 i)
                           (recur (dec i)))))]
          (when (or (nil? holder) (open? holder)) name))))))

(defn- read-python [{:keys [roots positions?]} path ^bytes payload]
  (let [text (String. payload StandardCharsets/UTF_8)
        _ (when-not (java.util.Arrays/equals payload (.getBytes text StandardCharsets/UTF_8))
            (throw (ex-info "Not UTF-8" {:type ::unreadable})))
        text (cond-> text (str/starts-with? text "\uFEFF") (subs 1))
        {:keys [children error?]} (tree-sitter/parse :python text)
        [parts package?] (module-parts roots path)
        module (str/join "." parts)
        qualify #(str module "." %)
        file {:text text :module module :package (if package? parts (vec (butlast parts)))}
        stars (for [node (tree-seq #(or (transparent? %) (type? % "module")) :children {:type "module" :children children})
                    :when (and (type? node "import_from_statement") (seq (typed node "wildcard_import")))
                    :let [target (absolute file (field node "module_name"))] :when target]
                target)
        file (assoc file :star? (boolean (seq stars)))
        top {:kind :module :name module :names (bindings file children)}
        scopes (list top)
        found (pieces file children true)
        name-of #(text-of file (field % "name"))
        classes (into {} (for [{:keys [inner] :as piece} found :when (type? inner "class_definition")
                               :let [name (qualify (name-of inner))]]
                           [name (assoc piece :bases (vec (distinct (base-names file scopes inner))) :scope (class-scope file name inner))]))
        file (assoc file :classes classes :bases (fn [class] (:bases (classes class))))
        class-forms
        (fn [name {:keys [node inner start end bases scope]}]
          (let [body (:children (field inner "body"))
                class-scopes (cons scope scopes)
                methods (for [{:keys [inner decorators] :as piece} (pieces file body false)]
                          (assoc piece :scope (function-scope file inner name decorators)))
                method? (set (map :inner methods))
                own (:names scope)
                assigned (attributes file class-scopes own methods)
                variables (for [[variable [{:keys [kind]}]] own :when (= :variable kind)] variable)
                ;; Without what the methods refer to, which are forms.
                rest-of (fn rest-of [node]
                          (cond (method? (undecorated node)) nil
                                (transparent? node) (mapcat rest-of (:children node))
                                :else (references file class-scopes node)))]
            (cons {:kind :class :name (name-of inner) :start start :text (without file start end methods)
                   :defines (cons name (map #(str name "." %) variables))
                   :aliases (concat (for [base bases] [(str name "*") (str base "*")])
                                    (when (next bases) (for [base bases] [(str name ".super()*") (str base "*")]))
                                    (when-not (class-like? name) [[(str name "()*") (str name "*")]])
                                    (variable-aliases file class-scopes name variables))
                   :references (concat (mapcat #(references file scopes %) (typed node "decorator"))
                                       (some->> (field inner "superclasses") (references file scopes))
                                       (mapcat rest-of body))}
                  (for [{:keys [node inner decorators start end]} methods
                        :let [method (str name "." (name-of inner)) class? (type? inner "class_definition")]]
                    {:kind (if class? :class :method) :name (str (alias/last-part name) "." (name-of inner)) :start start :text (subs text start end)
                     :defines (concat [method]
                                      (when class? (map #(str method "." %) (keys (bindings file (:children (field inner "body"))))))
                                      (map #(str name "." (first %)) (assigned start)))
                     :aliases (concat (when-not class? (function-aliases file class-scopes method inner name decorators))
                                      (mapcat (fn [[attribute type]] (holding (str name "." attribute) type)) (assigned start)))
                     :references (concat (mapcat #(references file class-scopes %) (typed node "decorator"))
                                         (definition-references file class-scopes inner name decorators))}))))
        forms
        (mapcat
         (fn [{:keys [node inner names decorators start end] :as piece}]
           (case (:type inner)
             "class_definition" (let [name (qualify (name-of inner))]
                                  (class-forms name (merge (classes name) piece)))
             "function_definition"
             [{:kind :function :name (name-of inner) :start start :text (subs text start end)
               :defines [(qualify (name-of inner))]
               :aliases (function-aliases file scopes (qualify (name-of inner)) inner nil decorators)
               :references (concat (mapcat #(references file scopes %) (typed node "decorator"))
                                   (definition-references file scopes inner nil decorators))}]
             [{:kind :variable :name (str/join ", " names) :start start :text (subs text start end)
               :defines (map qualify names)
               :aliases (variable-aliases file scopes module names)
               :references (references file scopes node)}]))
         found)
        elsewhere? (into #{} (comp (mapcat :defines)) forms)
        others (for [[name [{:keys [kind]}]] (:names top) :when (and (= :variable kind) (not (elsewhere? (qualify name))))] name)
        piece? (set (map :node found))
        rest-of (fn rest-of [node]
                  (cond (piece? node) nil
                        (transparent? node) (mapcat rest-of (:children node))
                        :else (references file scopes node)))
        forms (cons {:kind :module :start 0 :text (without file 0 (count text) found)
                     :defines (cons module (map qualify others))
                     :aliases (concat (for [star (distinct stars)] [(str module "*") (str star "*")])
                                      (variable-aliases file scopes module others)
                                      ;; What others may import from here, where it is not
                                      ;; plainly from elsewhere.
                                      (for [[name [{:keys [kind target]}]] (:names top)
                                            :when (and (= :import kind) (not= target (qualify name))
                                                       (not (standard-library (root target)))
                                                       (or package? (= (first parts) (root target))))]
                                        [(qualify name) target]))
                     :references (mapcat rest-of children)}
                    forms)
        defined (into #{} (mapcat :defines) forms)
        aliases (reduce (fn [found [name target]] (update found name (fnil conj []) target)) {} (mapcat :aliases forms))
        ;; A module of a package has a name in that of the package.
        open? (into #{module} (for [[name {:keys [bases]}] classes :when (next bases)] name))
        called (memoize #(used aliases defined open? %))]
    (cond-> {:ns module
             :forms (vec (for [{:keys [kind name text defines aliases references]} forms]
                           (cond-> {:ns module :kind kind :name name :text text :defines (set defines)
                                    :uses (into #{} (keep (comp called first)) references)
                                    :aliases (set aliases)}
                             ;; To compare with other tools.
                             positions? (assoc :references (for [[target node] references :let [name (called target)] :when name]
                                                             [(:from node) name])))))}
      error? (assoc :error "Has syntax errors"))))

(defn reader
  "A reader for the index, `(code/index! conn {:readers [code/clojure (python/reader)]})`,
  and for `geschichte.code/diff`.

    :roots  directories from which modules are imported, like [\"backend\"] when
            \"backend/app/main.py\" is app.main. A directory called src is one
            without being named; otherwise it is that of the repository."
  ([] (reader nil))
  ([opts]
   {:name :python :version 1 :extensions #{"py" "pyi"}
    :read (fn [path payload] (read-python opts path payload))}))
