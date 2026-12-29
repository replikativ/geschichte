# Serving repositories

`geschichte.server` makes repositories available at one address, to every Git
client and to programs that ask about their history and code. It comes as a
server of its own for a directory of repositories, and as a Ring handler for
applications with their own accounts.

Experimental: names and answers may still change.

## A server of its own

From a checkout of Geschichte:

```console
$ clojure -M:server --dir /srv/geschichte --token ada
2mXn…                                     # ada's token, shown only once
$ clojure -M:server --dir /srv/geschichte --port 8080
Serving /srv/geschichte at http://127.0.0.1:8080/
```

Any Git client can use it. Git asks for a user name and a password, which is the
token, and `git config credential.helper` decides where it is kept:

```console
$ git remote add origin http://127.0.0.1:8080/ada/notes.git
$ git push origin main                    # makes the repository
```

A user may write to the repositories below their own name. More is said in
`users.edn` in the directory, which can be changed while the server runs:

```clojure
{"ada" {:token "9f86d0…" :write ["team"]}               ; also team, team/site, …
 "bob" {:token "2c26b4…" :read ["ada/notes" "team"]}}   ; all may be read if not said
```

It has only the hashes of the tokens. With `--public` everyone may read
everything without an account. `--no-index` leaves out the questions about code.

The server speaks plain HTTP and listens only to its own machine. Put a proxy
with TLS in front of it before you give it another `--host`, as tokens can
otherwise be read on the way. It must be the only process that writes to the
repositories in its directory, so do not use `ges` in them while it runs.

A repository made by a push has no checkout (`core.bare`). One that `ges init`
made in the directory is served, too, but the branch checked out there cannot be
pushed to.

## Large files

Clients with [Git LFS](https://git-lfs.com) can keep videos and other large files
beside the history, which then has only a small pointer to each:

```console
$ git lfs track '*.mp4'
$ git add .gitattributes call.mp4 && git commit -m 'A call' && git push
```

They use the account of the repository. Whoever may read it may read them, also in parts
(`Range`), and whoever may write may add to them. There are no locks. The files are
in a store next to that of the repository, `store-lfs`, which has to be part of its
backups. Behind a proxy with TLS say `--origin https://git.example.org`, as clients are
told the addresses of the files. A file can be [erased](storage.md#files-beside-the-history)
for good; clients are then told so (410).

`ges` does not use Git LFS yet: it shows the pointers, and adds large files to the
history itself.

## Questions

Below `/-/` of a repository are answers in JSON, or in EDN with
`Accept: application/edn`:

| question | parameters | answer |
|---|---|---|
| `refs` | | branches and tags, and the current branch as `head` |
| `commits` | `rev`, `n` | the latest commits, 30 if not said |
| `tree` | `rev`, `path` | what is in a directory |
| `file` | `rev`, `path` | the bytes of a file |
| `diff` | `from`, `to`, `path`, `patch` | what changed between two commits, or since the parent of `to`: for each file its `patch`, and as `code` the definitions that changed and what they affect |
| `definitions` | `name`, `ref` | where a name is defined |
| `uses` | `name`, `ref`, `text` | what refers to it |
| `impact` | `name`, `ref`, `text` | what refers to it, what refers to that, and so on |
| `affected` | `from`, `to`, `tests`, `text` | what the changes on a branch may affect: those since `to` left `from`, or in its last commit |
| `history` | `name`, `ref` | the commits that changed its definition |
| `check` | `from`, `to`, `tests` | what the [checks](code-search.md#mistakes-and-what-code-does) find in the Clojure code at `to`, or only what is new since it left `from` |
| `ask` | `question`, `name`, `rev` | one of the questions there, like `affected` or `key-reads` |

```console
$ curl -H "Authorization: Bearer $TOKEN" \
    'http://127.0.0.1:8080/ada/datahike/-/uses?name=datahike.versioning/branch!'
[{"path":"src/datahike/api/impl.cljc","line":400,"kind":"defn","name":"branch!", …
```

`uses`, `impact` and `affected` return the first line of each form as `summary`, and
with `text=true` all of its `text`. The last two return them as `rows` with their
`distance`, and as `unknown` the names by which some may be
[missing](code-search.md). So this asks which tests to run for a branch:

```console
$ curl -H "Authorization: Bearer $TOKEN" \
    'http://127.0.0.1:8080/ada/datahike/-/affected?from=main&to=my-feature&tests=true'
```

`check` and `ask` are experimental. They read all Clojure code of a commit when they are
first asked about it, one question at a time, which can take a minute. Until then the
answer is 503 as well; ask again. They return `findings` and `rows`, with `unread` for places
that could not be read, and `light` if values were not followed everywhere, as the program
is too much for that. Neither is there if no file differs. If it is too much for the server altogether, the answer is 422. The
settings in `lesart.edn` count, but a repository's own checks do not run on the server.

A revision is an object ID or the name of a branch or tag. The five from `definitions` to
`history`, whose `ref` or `to` is a branch or tag, use the index of [`geschichte.code`](code-search.md), for Clojure and what lesart reads:
Python, TypeScript, Go, Java, Rust, Office documents and Markdown, and PDF files
if `org.apache.pdfbox/pdfbox` is there, too (the `:pdf` alias). The current branch is indexed after
each push, another one when it is first asked about. Until a new repository is
indexed, which takes a minute or two for thousands of commits, the answer is 503
with `Retry-After`.

## In an application

```clojure
(require '[geschichte.server :as server])

(server/handler
 {:open      (fn [name] (object-store-of name))      ; or nil
  :principal (fn [request] (user-of (server/credentials request)))
  :may?      (fn [{:keys [principal repository op]}] …)   ; :read or :write
  :may-update? (fn [{:keys [principal repository ref kind fast-forward? push-options object-store]}]
                 (or (not= ref "refs/heads/main") fast-forward? "main cannot be rewritten"))
  :on-push   (fn [{:keys [principal repository updates push-options]}] …)
  :lfs       (fn [name create?] (large-files-of name)) ; from geschichte.lfs.store/open!, or nil
  :origin    "https://git.example.org"
  :prefix    "/git"})
```

The handler takes Ring maps without depending on Ring. Request bodies have to
reach it as a stream: a middleware that reads them into memory would do so with
whole packs. The same goes for the bodies it returns, which the web server has to
close. See the docstring for all options, and [Accepting
pushes](clojure-api.md#accepting-pushes) for a handler of a single repository.

Whoever may read a repository may read every object in it, also those that no
branch leads to any more. Who may not read one gets the same answer as for one
that does not exist.
