# Searching Clojure code

A Geschichte repository is a Datahike database: its commits, refs and files are
data you can query (see [Querying](querying.md)). `geschichte.code` adds the
Clojure code in it: what each top-level form defines, which vars and keywords it
refers to, and which commits changed it.

| question | namespace | needs |
|---|---|---|
| who uses or defines this, and how did it change? | `geschichte.code` | |
| what is *like* this? | `geschichte.code.embed` | `:embed` alias |
| the same for Python, TypeScript, Go, Java and Rust | `geschichte.code.lesart` | `:lesart` alias |
| … for Word, Excel, PowerPoint and LibreOffice | the same | `:lesart` alias |
| … for Markdown | the same | `:lesart` and `:markdown` aliases |
| … for PDF files | the same | `:lesart` and `:pdf` aliases |
| what does this do, is anything wrong with it? | `geschichte.code.project` | |
| what has this *structure*? | `geschichte.code.ast` | `:ast` alias |

The answers combine with each other and with the commits in one Datalog query.

## On the command line

`ges code` answers about the files as they are in the directory, with what is not
committed. It works in any Git checkout; nothing has to be imported.

```console
$ ges code uses datahike.versioning/branch!
src/datahike/api/impl.cljc:400: (defn branch! [conn from new-branch]
test/datahike/test/gc_test.cljc:81: (deftest datahike-gc-versioning-test
...
$ ges code uses :geschichte.commit/git-oid     # who reads or writes an attribute
$ ges code uses datahike.gc                    # who requires a namespace
$ ges code definitions datahike.versioning/branch!
$ ges code history datahike.versioning/branch!
$ ges code impact datahike.versioning/branch!  # also what uses its users, and so on
$ ges code impact --tests datahike.db/with     # only tests, the nearest first
$ ges code changed                             # what is not committed, by definition
M src/datahike/gc.cljc:446: datahike.gc/gc-storage!
$ ges code changed v0.8.2000 src               # since a revision
M src/datahike/api/impl.cljc:89: datahike.api.impl/create-database
A src/datahike/api/impl.cljc:431: datahike.api.impl/fast-forward!
...
$ ges code affected --tests                    # the tests to run for it
$ ges code affected --tests --merge-base main  # … for all that a branch did
$ ges code unused                              # private, and nothing refers to it
$ ges code unused --since                      # and since which commit
src/datahike/query/plan.cljc:1002: (defn- build-entity-groups ; unused since 2ad28fdbe7 2026-05-12 fix(query/planner): …
$ ges code definitions datahike.api/q          # made by a macro, see below
src/datahike/api.cljc:109: (emit-api) ; seems to define datahike.api/q
$ ges code unresolved                          # uses names that nothing defines
```

`impact` prints the distance in front: 1 for what uses the name itself. It goes from
what implements a protocol to all who call the methods in it, and from a fixture to
the tests of its namespace. `affected` does the same for all that
changed since a revision, `HEAD` if none is given, with the changed forms first (0).
`unused` is for Clojure; with `--all` it also lists public definitions, which others
may use from outside, or a macro. It says so when only tests use one.

How far to trust `affected --tests`: we recorded which methods each test of three
projects runs on the JVM, and compared that with what a change of a function selects,
for 300 functions of each.

| | tests | of the tests that run a function, found | functions with all of them found | selected (median) | run it (median) |
|---|---|---|---|---|---|
| Geschichte | 434 | more than 99.9% | 299 | 44 | 17 |
| Datahike | 2,117 | more than 99.9% | 289 | 978 | 44 |
| Spindel | 2,051 | 99.9% | 283 | 216 | 64 |

It rather selects too much: a name that is used may not be called, and who calls a
method of a protocol gets there by any type. What it misses is reached through a library
that calls back, `ns-resolve` and the like, so run all tests before a merge. A changed
macro is followed like a function, but was not part of this, as it does not run in a test.

`changed` compares as `git diff` does: with nothing for what is not committed, a
revision, a range like `v1..v2`, `main...` or `--merge-base main` for what was done
since a branch left `main`. It says what was added (`A`), edited (`M`), moved to
another file (`R`) or removed (`D`), also of calls at the top of a Clojure file, and what reads as before while its names mean
something else (`N`), because the `ns` form requires another namespace, say.

The native `ges` also reads Python, TypeScript, Go, Java, Rust, Markdown and Office
files, by the names of `geschichte.code.lesart` below:

```console
$ ges code uses app.model.Task.run             # also in the documentation
$ ges code uses docs/plan.md                   # links to a note
$ ges code uses "budget.xlsx#Sheet1!B3"        # formulas over a cell
$ ges code history docs/plan.md#property-status
```

On the JVM it reads those whose aliases are given. Files that could not be read
completely are named on standard error.

The files are those that `git status` would look at: tracked, or not ignored. Only
those that changed since the last question are read, so that the first question takes
some seconds and the others a fraction of one. `history` and `unused --since` are about
commits and first read all of them, which takes a minute or two for some thousand.

Beside Git the index is a Datahike database in `.git/geschichte`, one for each work
tree, which can be deleted at any time. Git's objects are read where they are.
`ges db query` queries it, with `"worktree"` as the name of these files:

```console
$ ges db query '[:find [?name ...] :in $ % :where (uses "worktree" ?form "clojure.core/eval") [?form :code.form/name ?name]]'
```

[Mistakes, and what code does](#mistakes-and-what-code-does) has `ges code check` and
`ges code ask`.

A Geschichte repository has the index in its own database. Without files in a
directory, as on a server (`--repo`), the answers are about what is committed. The
commands exit with 1 when they find nothing.

## From Clojure

`geschichte.code.project` asks what `ges code` does, and is made to stay open, in a
REPL or for an agent. Each question looks for changed files first:

```clojure
(require '[geschichte.code.project :as project])

(def p (project/open "path/to/project"))     ; Git or Geschichte; close it with .close
(project/uses p "app.core/start")
(project/changed p)                          ; :change, :path, :line, :before, :after
(project/changed p "main" {:merge-base? true})
(project/affected p "HEAD" {:tests? true})   ; the tests to run, the nearest first
(project/history p "app.core/start")
```

`(project/of conn)` is about the worktree in a Geschichte database, as
`repo/write!` leaves it, without a directory.

Below that, `geschichte.code` has the index of any ref:

```clojure
(require '[geschichte.code :as code])

(code/index! conn)
;; => {:ref "refs/heads/main" :commit "2181eb4…" :commits 2050 :unreadable {}}

(code/uses conn "datahike.versioning/branch!")
;; => [{:path "src/datahike/api/impl.cljc" :line 400 :kind :defn :name "branch!"
;;      :ns "datahike.api.impl" :defines ["datahike.api.impl/branch!"] :text "(defn …"} …]
(code/definitions conn "datahike.versioning/branch!")
(code/impact conn "datahike.versioning/branch!")   ; the same with :distance
(code/unused conn {:since? true})                  ; the same with :since, a commit
(code/changed conn "2181eb4…" "ebbd623…")          ; :change, :before and :after
(code/history @conn "datahike.versioning/branch!")
;; => [{:commit "ebbd623…" :time … :author … :message … :path … :before nil :after "(defn …"} …]
```

`index-files!` indexes files that are in no commit under a name of your own, which
the others then take as `:ref`.

The first three and `unused` take `{:brief? true}`: the maps then have the first
line as the `:summary` instead of the `:text`, which is faster for long lists. In a
process that keeps the connection open they take some 20 to 200 ms, a new
process has to load what it needs of the index first.

`index!` adds its schema by itself, works for every branch or tag (`:ref`), and
reads only commits it has not seen. Call it after each commit or push, for
instance from the server that receives the pushes: the files need not be checked
out. Nothing is loaded or evaluated.

It adds about 150 MB and takes one to two minutes for the 2,050 commits of Datahike, 1 MB
and 4 seconds for Geschichte's own.

## Mistakes, and what code does

*Experimental, for Clojure.* The index knows which names a form refers to. lesart can
also [follow values](https://github.com/replikativ/lesart/blob/main/doc/clojure.md):
which function a call runs when it was passed in as an argument, and how a
parameter of a request gets into a query, five functions later.

```console
$ ges code check                       # all that it finds
$ ges code check main --merge-base     # … that this branch adds
path-from-outside: Text from a request names a file. With `../` it can name any file. …
  src/shop/store.clj:12: shop.store/image
    :params from src/shop/web.clj:31: shop.web/show
    to src/shop/web.clj:33: shop.web/show
$ ges code check --list                # what the checks are about
```

`check` exits with 1 if it finds something, like a test that fails. With a revision it
compares by name: neither lines nor files that move make a finding new. What is only in
tests counts with `--tests`, which reads them as well and takes longer. A finding is a
place to look at: read the way that the value took, and if one step of it is wrong, so
is the finding. The shorter the way, the surer it is.

```console
$ ges code ask                         # the questions
$ ges code ask affected shop.store/image       # all that calls it, at any distance
$ ges code ask does shop.core/start            # what it writes, prints, waits for
$ ges code ask key-reads :item/price           # and who reads this key
$ ges code ask '[:find ?library ?code ?site :in $ % ?effect
                 :where [?l :effect ?effect] [?site :names ?l] [?l :name ?library] [?site :in ?code]]' '"io"'
```

In some programs, like interpreters, any value can get anywhere. `ges` then warns that it
follows none in maps and lists from one function to another. Who calls whom is found as
well as before, but some text from outside is lost. It also names each place that it could
not read, like a bracket too much: nothing is known about what is there.

`affected` here is stricter than `ges code impact`: that one follows names, and so also
what mentions a function without calling it. To choose tests use `ges code affected --tests`,
which was measured for it and takes less time.

Tests do not count here either, without `--tests`.

These two read the whole program each time that `ges` is called: TIMES. In a REPL the
result is kept until a file changes, and a question takes milliseconds:

```clojure
(project/check p)                              ; :check :path :line :code :from :way
(project/check p "main" {:merge-base? true})   ; what is new
(project/ask p :affected "shop.store/image")
(project/program p)                            ; a database for d/q, with lesart.clojure.checks/rules
```

### Checks of your own

What holds in one project only is worth a check more than anything else: that only one
namespace talks to the database, that nobody asks the clock. They go into the file
`lesart.edn` at the root of the repository:

```clojure
{:checks
 {:clock
  {:about   "Take the time as an argument, so that tests can set it."
   :query   [:find ?code ?site :in $ %
             :where [?library :name "System/currentTimeMillis"]
                    [?site :names ?library]
                    [?site :in ?code]]
   :reports "(ns a) (defn f [] (System/currentTimeMillis))"
   :passes  "(ns a) (defn f [now] now)"}}
 :parameters {:forbidden-dependency {:layers [["shop.core" "shop.web"]]}}
 :without    [:misspelled-key]}
```

This works well for an agent, too, which can write the check before it repairs the code:

1. Write the code to report into `:reports` and the code that is fine into `:passes`.
   `ges code check` refuses a check that does not agree with its examples.
2. Put an example into a file and look at `ges code facts example.clj`. These are the
   `[entity attribute value]` that a query can find.
3. Try the query with `ges code ask`, on the whole project.
4. Look through what it finds. What is fine there belongs into `:passes`.

The [documentation of lesart](https://github.com/replikativ/lesart/blob/main/doc/clojure.md)
explains the attributes, the rules, and what else the file can say. Queries can call
the functions of `clojure.core` and `clojure.string` that have no effects, and no
others, so that you can check code that you do not trust.

### Python

`ges code check --python` and `ges code ask --python QUESTION NAME` do some of this for
Python: text from outside that gets into SQL, a command, a page or a file name, weak hashes
and the like, and `callers`, `callees` and `affected`. `lesart.edn` can leave checks out
with `:without`.

### Python

With `--python`, `check` follows text from a request to SQL, commands, files and so on, and
`ask` answers `callers`, `callees` and `affected`, as in
`ges code ask --python callers shop.store.find`. This needs all of lesart, as the native
`ges` has it, and knows Flask but not yet Django or FastAPI.
[How good it is](https://github.com/replikativ/lesart/blob/main/doc/taint.md) depends on the project.

## What is stored

A form (`:code.form/*`) is stored once for all files and commits it is in:
`:text`, `:kind` (`:defn`), short `:name`, `:ns`, and with many values

- `:defines`: `"namespace/name"` of the vars it defines, including those of
  `defrecord`, `defprotocol` or a surrounding `do`. An `ns` form defines
  `"namespace"`.
- `:uses`: `"namespace/name"` of the vars it refers to, as calls or otherwise.
  An `ns` form uses the namespaces it requires.
- `:keywords`: the qualified keywords in it, with aliases resolved.
- `:aliases`: what names stand for that other files may use, `"app.Task -> app.model.Task"`
  (see [Other languages](#other-languages)). `uses` and `definitions` follow them; a query of your
  own sees names as the file has them.

`:listing` has the name, kind, definitions and first line of a form once more in one
string, so that long lists need not load the texts. It is for `geschichte.code`.

A file at an indexed ref (`:code.file/*`) has its `:path`, `:ns`, `:forms`,
the `:lines` where these begin (packed, use `definitions`), the `:reader` that read
it and its `:ref`, which leads to `:code.ref/name` and `:code.ref/commit`. A change
(`:code.change/*`) has the `:commit`, the `:path`, and the forms the commit
`:added` and `:removed` there; a merge has only those that differ from all its
parents. For files with positions, such as workbooks, it also has the `:moves`,
and for a merge the `:parent` that the file is from, or that the change is relative
to when it is from neither.

So these are plain queries:

```clojure
;; functions nothing in the repository refers to but themselves
(d/q '[:find ?path ?var
       :where [?file :code.file/ref ?ref] [?file :code.file/forms ?form]
              [?form :code.form/kind :defn] [?form :code.form/defines ?var]
              [?file :code.file/path ?path]
              (not-join [?var ?ref ?form]
                [?user :code.form/uses ?var] [(not= ?user ?form)]
                [?other :code.file/forms ?user] [?other :code.file/ref ?ref])]
     @conn)

;; attributes of the database that no code mentions
(d/q '[:find [?attribute ...]
       :where [?a :db/ident ?attribute] [?a :db/valueType _]
              (not [_ :code.form/keywords ?attribute])]
     @conn)

;; who changed code that uses a var
(d/q '[:find ?author (count-distinct ?commit)
       :where [?form :code.form/uses "datahike.api/transact"]
              [?change :code.change/added ?form] [?change :code.change/commit ?commit]
              [?commit :geschichte.commit/author ?author]]
     @conn)
```

### Rules

`code/rules` has rules to build on. `?ref` is the name of a ref, like
`"refs/heads/main"`, or `"worktree"` for the files as they are:

| rule | |
|---|---|
| `(present ?ref ?form)` | the form is in a file at the ref |
| `(uses ?ref ?form ?name)` | the form refers to the name |
| `(affected ?ref ?form ?name)` | … or to what such a form defines, and so on |
| `(requires ?ref ?ns ?other)` | a namespace or module requires another of the ref |
| `(depends-on ?ref ?ns ?other)` | … directly or through others |

```clojure
;; tests that a change of this function may affect
(d/q '[:find [?test ...]
       :in $ % ?ref ?name
       :where (affected ?ref ?form ?name)
              [?form :code.form/kind :deftest] [?form :code.form/defines ?test]]
     @conn code/rules "refs/heads/main" "datahike.db.utils/validate-attr")

;; namespaces that require each other in a circle
(d/q '[:find [?ns ...] :in $ % ?ref :where (depends-on ?ref ?ns ?ns)]
     @conn code/rules "refs/heads/main")

;; a rule of your own: the user interface must not reach the storage
(d/q '[:find ?ns ?other
       :in $ % ?ref
       :where (depends-on ?ref ?ns ?other)
              [(clojure.string/starts-with? ?ns "app.ui.")]
              [(clojure.string/starts-with? ?other "app.storage.")]]
     @conn code/rules "refs/heads/main")
```

A rule looks up only what follows from the arguments that are known. On the command
line, `%` gets these rules by itself, and `ges db query` adds those that you give it:

```console
$ ges db query '[:find ?ns :in $ % ?ref :where (depends-on ?ref ?ns ?ns)]' '"refs/heads/main"'
```

It asks the index as it is. Any `ges code` command brings it up to date.

## How names are resolved

`lesart.clojure` reads each form without evaluating it and resolves names
with the aliases and refers of the file's `ns` form, leaving out local names. A
`.cljc` file is read for Clojure and for ClojureScript, whose core functions
both count as `clojure.core`. A type or protocol is found by its name,
`my.ns/Point`, also where it is imported as a class, called as `(Point. 1 2)` or
is a type hint. Compared with clj-kondo, it finds more than 99% of the references
in Datahike and Simmis; `clojure -M:check-reader ~/project src test` lists the
differences for a project.

It does not expand macros, so it misses references that a macro creates, and may
take a name bound by an unknown macro for a var. What a macro defines is worked out
from what is there (`geschichte.code.generated`): if code uses `api/q`, there is a
namespace `api` and nothing in it defines `q`, then a macro that is called there does,
the one that mentions the name if there is such a call. `definitions` returns that
call with `:generated? true`. `impact` and `affected` go on through it: when the macro
or a table that it reads lists `query/q`, or its namespaces require one that defines
`q`, then `api/q` depends on that one, and else on all that the macro uses. What is
left are names that nothing explains, for instance because a function calls `intern`.
`unresolved` lists who uses them, and `impact` and `affected` have those that matter in
their metadata as `:unknown`, which `ges` prints as a warning. The Datalog rules know
nothing of all this. Methods, fields and the classes
of Java are left out. A form that cannot be read keeps its text, and the file
is listed under `:unreadable`.

This is close to Datomic's [codeq](https://github.com/Datomic/codeq) (2012),
which imported Git history and followed definitions through it.

## Other languages

`geschichte.code.lesart` reads Python, TypeScript and JavaScript, Go, Java and
Rust with [lesart](https://github.com/replikativ/lesart), which finds definitions
and references by reading the source. It is a library of its own that you add,
`org.replikativ/lesart`, plain Java and Clojure with nothing native in it:

```clojure
(require '[geschichte.code.lesart :as files])
(def readers (into [code/clojure] (files/readers conn)))

(code/index! conn {:readers readers})
(code/uses conn "app.model.Task.run")                    ; who calls the method
(code/definitions conn "app.Task")                       ; where a package has it from
(code/history @conn "github.com/BurntSushi/toml.Decode")
```

A name is that by which others import it; lesart's
[README](https://github.com/replikativ/lesart#what-things-are-called) has them for
each language. They depend on files like `go.mod`, `Cargo.toml` and
`tsconfig.json`, which `readers` takes from the latest commit of the current
branch, or of another `:ref`. `:formats [:python :go]` reads only these languages,
and `:settings {:python {:roots ["services/api"]}}` corrects what it found.
Documents are formats, too: `:markdown`, `:office` and `:pdf`. Their readers need
nothing from the repository, so the sections below take them from lesart directly.

`task.run()` counts as a use when the source says what `task` is, also in another
file. What it does not say is missing: this is no type checker. For how much that
is, see [Accuracy](https://github.com/replikativ/lesart/blob/main/doc/accuracy.md).

Things to know:

- Only files that change are read again. After a module or package gets another
  name, the other files are still in the index by the old one: index again in a
  new repository, or give the readers a higher `:version`.
- The first time takes a while: on 12 threads 8 seconds for the 677 commits of
  itsdangerous (Python) and 15 for the 533 of BurntSushi/toml (Go), whose
  files are larger. Later commits take what their own files do.

## Office documents

`lesart.office` reads the files of Word, Excel and PowerPoint, and of
LibreOffice (`.odt`, `.ods`, `.odp`), into the same index. It needs
`org.replikativ/lesart` and is only used where it is named:

```clojure
(require '[lesart.office :as office])
(def readers [code/clojure (office/reader)])

(code/index! conn {:readers readers})

(code/history @conn "budget.xlsx#Assumptions!B1")
;; => [{:message "Budget" :before nil :after "0.19" …}
;;     {:message "Raise the tax rate" :author … :before "0.19" :after "0.21" …}]
(code/uses conn "budget.xlsx#Assumptions!B1" {:readers readers})
;; => [{:path "budget.xlsx" :kind :formula :name "Budget!B5" :text "=B4*(1+Assumptions!B1)" …}]
```

A cell may have been elsewhere before a row was inserted. With the readers,
`history` follows it, and tells its `:name` after each commit:

```clojure
(code/history @conn "budget.xlsx#Budget!B9" {:readers readers})
;; => [{:message "Budget"          :name "Budget!B8" :before nil  :after "20" …}
;;     {:message "Dearer ink"      :name "Budget!B9" :before "20" :after "25" …}]
```

That is the history of what is at this place in the current branch, or at another
`:ref`. When a merge took the file of one side, it is that of this side. Files
that were renamed are not followed. Moves are recognised as described for `diff`
[below](#reviewing-a-change).

Its forms are cells, sections of a document (`"report.docx#Scope"`) and slides;
the docstring of `lesart.office` has the details. Templates and files with macros
are read too; `.doc`, `.xls` and `.ppt` are not, convert them first. It reads
formulas but does not compute them, and does not tell what looks different. Files
may have 25 MB. Of a workbook with more than 5,000 cells the index has formulas and text only, and no
more of them than that; it is then listed under `:unreadable`. Ranges of more
than 500 cells are used by one name, `"budget.xlsx#Sheet1!A1:A9999"`.

A reader is a map with a pure function, so you can write one for other files:
see the docstring of `code/clojure`. One that is added later reads its files in
all of history, and only those.

## Markdown

`lesart.markdown` reads Markdown with the wiki links, block anchors and
properties of Obsidian. It needs `org.replikativ/lesart` and the libraries of the
`:markdown` alias:

```clojure
(require '[lesart.markdown :as markdown])
(def readers [code/clojure (markdown/reader)])

(code/index! conn {:readers readers})
(code/history @conn "notes/plan.md#Costs")            ; a section
(code/history @conn "notes/plan.md#property-status")  ; a property
(code/uses conn "notes/plan.md" {:readers readers})   ; links to it, wiki links too
(code/uses conn "geschichte.repo/commit!" {:readers readers}) ; code and what documents it
```

A section goes up to the next heading, of whatever level. A section also has the
names by which links go to it, `"notes/plan.md#open-questions"` or
`"notes/plan.md#^block-id"`. Vars, keywords, and what other languages define count
when inline code has their full names. Wiki links are names in lower case that
stand for a note: `"[[plan]]"` for all that are called so in any directory, and
`"[[projects/plan]]"` for one.

Files that are not UTF-8, larger than 2 MB, or whose properties are no valid YAML
are listed under `:unreadable`.

The parser below it, `lesart.markdown.syntax`, can be used by itself: see
[Documents](https://github.com/replikativ/lesart/blob/main/doc/documents.md) in
lesart.

## PDF files

`lesart.pdf` reads the text of PDF files. It needs
`org.replikativ/lesart` and `org.apache.pdfbox/pdfbox`:

```clojure
(require '[lesart.pdf :as pdf])

(code/index! conn {:readers [code/clojure (office/reader) (pdf/reader)]})
(code/history @conn "contract.pdf#4. Payment")
(code/diff "contract.pdf" old-bytes new-bytes {:readers [(pdf/reader)]})
```

A PDF only says where each letter is. The reader puts lines together to
paragraphs and leaves out page numbers and repeated headers, so text that moved
to another line or page is no change. Its forms are sections, by the bookmarks of
the file or else by large and bold lines; where it finds no headings, pages,
`"scan.pdf#page-3"`. Filled-in form fields and comments are read too.

What to expect:

- Reports, contracts and laws usually get good sections. Forms, invoices and
  tables get their text, but its order may not be that in which one reads.
- When a heading gets another number, its section counts as a new one.
- Scans have no text. Their pages are named under `:unreadable`: recognise the
  text with a tool of your choice and commit it as a file of its own.
- In a file without its own fonts, spaces may depend on the fonts of the machine.
- Reading happens in your process. There are limits for hostile files, but they
  cannot rule out every way to use up memory: read files of strangers in a
  process of their own.

## Reviewing a change

`diff` compares two versions of a file. It needs neither index nor repository:

```clojure
(code/diff "budget.xlsx" old-bytes new-bytes {:readers [(office/reader {:every-cell? true})]})
;; => {:changes  [{:kind :value :name "Assumptions!B1" :before "0.19" :after "0.21" …}]
;;     :affected [{:kind :formula :name "Budget!B5" :text "=B4*(1+Assumptions!B1)" …}]
;;     :parts    ["xl/worksheets/sheet1.xml"]}
```

When rows or columns were inserted or deleted, the cells that only moved are not
changes, and neither are formulas that were adjusted to it:

```clojure
;; => {:moves   [{:sheet "Budget" :inserted "5:5"}]
;;     :changes [{:kind :value :name "Budget!B5" :before nil :after "120" …}
;;               {:kind :value :name "Budget!B9" :was "Budget!B8" :before "20" :after "25" …}]
;;     …}
```

A program that inserts a row without adjusting the formulas breaks them: they
are changes then. The moves are found by what is in the cells. They are what
explains the difference with the fewest changes, not a record of what someone
did, and together with the changes they are always the whole difference.

`:results` are the formulas that come to something else, edited or not:

```clojure
;; => {:results [{:kind :formula :name "Budget!B5" :before "142.8" :after "145.2" …}]
;;     …}
```

They are the results that Excel or LibreOffice stored when the file was saved.
Nothing is computed here. A file written by a library often has none, then
`:after` is nil, or still has the old ones: if there are `:affected` formulas but
no `:results`, open and save it in a spreadsheet program before you rely on it.
Formulas like `NOW()` have another result with every save. The index does not
contain results.

`:affected` is what stayed the same but uses what changed, through any number of
steps. `:parts` are the parts of the document that differ in any way: when there
are other ones than the changes explain, something changed that is not read, such
as a style, a picture or a macro. If there are `:errors`, a version could not be
read in full. With `:every-cell?` it reads all of them, up to half a million; 100,000
take one to two seconds.

## Publishing a commit with its index

`index!` transacts after a commit was made. An application that prepares its
commits can have both in one transaction, so that no reader sees one without the
other:

```clojure
(code/install! conn)                               ; once
(let [files {"budget.xlsx" new-bytes "old.docx" nil} ; what the commit changes
      _     (…)                                    ; write and stage them
      plan  (repo/prepare-commit conn {:message "Raise the tax rate" :author "Ada"})
      index (code/commit-tx @conn plan files {:readers readers})]
  (d/transact conn [[:db.fn/call (fn [db] (into (repo/prepared-commit-tx db plan) index))]]))
```

`commit-tx` reads the changed files and writes nothing. It returns nil for a merge,
and when the index is not at the parent of the commit or was made with other readers; the
commit is then published without, and `index!` catches up. Editing a cell adds
about 30 ms to the transaction; a new workbook of 5,000 cells two to three
seconds, after which further edits are as quick.

## Finding similar code, `:embed`

Embed each distinct form and index the vectors in
[Proximum](https://github.com/replikativ/proximum); a nearest-neighbour search is
then a Datalog `:where` clause (no manual bitset plumbing — via datahike's
external-engine query-spec-fn). The embedder is **pluggable** — any
`(fn [texts] -> [float[]])`;
[pretrained-rstr](https://github.com/replikativ/pretrained-rstr) is one.

```clojure
(require '[geschichte.code.embed :as embed])

(d/transact conn (embed/embedding-schema))
(d/transact conn (embed/index-declaration
                  {:dim 384 :capacity 20000
                   :store-config {:backend :file :path "/tmp/code-vectors"
                                  :id (random-uuid)}}))
(embed/index! conn my-embed-fn)          ; embeds forms lacking an embedding
```

Now KNN is a clause. Two binding shapes: `[?e]` (filter — entities only) and
`[[?e ?distance]]` (retrieval — entity + cosine distance):

```clojure
;; nearest to a query vector, joined to provenance
(d/q '[:find ?name ?distance
       :in $ ?qvec
       :where
       [(datahike.index.secondary.proximum/knn :code/embeddings ?qvec 10) [[?e ?distance]]]
       [?e :code.form/name ?name]]
     @conn (my-embed-fn ["reduce a collection to a single value"]))
```

### Semantic × syntactic — one query

The clause composes with the references. "Reduce-like code that uses an
explicit `loop`" — semantics find the family, syntax picks the imperative ones:

```clojure
(d/q '[:find [?name ...]
       :in $ ?qvec
       :where
       [(datahike.index.secondary.proximum/knn :code/embeddings ?qvec 50) [?e ...]]
       [?e :code.form/uses "clojure.core/loop"]
       [?e :code.form/name ?name]]
     @conn reduce-vec)
;; => on Clojure's history: iter-reduce, iterator-reduce!, …
```

### Semantic × temporal — dead ends

Every version of the code is indexed. To search only abandoned code, leave out
the forms that an indexed ref still has: `(not [_ :code.file/forms ?e])`. On
Clojure's history, the nearest abandoned neighbours of the modern `reduce` are
Rich Hickey's 2008–2009 hand-recursive implementations.

## Finding by structure, `:ast`

`:code.form/uses` is references; `geschichte.code.ast` goes to full control-flow
structure via `tools.analyzer` — `:loop`/`:recur`/`:if` presence and counts.
Analysis is heavier and can fail on forms referencing unresolvable host classes,
so run it **on-demand over a small result set** (a KNN neighbourhood), not as a
full index:

```clojure
(require '[geschichte.code.ast :as ast])

;; classify a semantic neighbourhood by implementation strategy
(for [{:keys [e name]} (embed/nearest @conn :code/embeddings reduce-vec 12)]
  (assoc (ast/shape-of @conn e) :name name))
;; => {:name "iter-reduce" :loop? true  :recur? true  :if 5 …}   ; imperative loop
;;    {:name "reduce"      :loop? false :recur? true  :if 2 …}   ; tail-recursive
;;    {:name "seq-reduce"  :loop? false :recur? false :if 1 …}   ; delegating
```

`ast/analyze` isolates `tools.analyzer.jvm`'s var-interning to a throwaway
namespace, so analyzing corpus code like `(defn map …)` never clobbers
`clojure.core` in your namespace.

## Why one store

None of these are expressible alone: Git has no joins, a vector database has no
ancestry, plain Datalog has no fuzzy similarity, and an AST index has no
semantics. Because a geschichte repository *is* a Datahike database, KNN, Datalog
joins, the commit DAG, and the AST live in one query engine — you ask for
"abandoned code semantically near this, that manually recurs, and who wrote it"
as a single query.
