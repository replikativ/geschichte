#!/usr/bin/env bash
set -euo pipefail

ges="$(cd "$(dirname "$1")" && pwd)/$(basename "$1")"
# Canonicalise temp dirs: on macOS $TMPDIR (/var/folders/…) is a symlink to
# /private/var/…, and `rev-parse --show-toplevel` returns the resolved path, so
# a raw mktemp path would not compare equal. `pwd -P` resolves the symlink.
mktmp() { cd "$(mktemp -d "${TMPDIR:-/tmp}/$1-XXXXXX")" && pwd -P; }
workspace="$(mktmp geschichte-native)"
agent="$(mktmp geschichte-agent)"
native_source="$(mktmp geschichte-git-source)"
local_clone="$(mktmp geschichte-local-clone)"
trap 'rm -rf "$workspace" "$agent" "$native_source" "$local_clone"' EXIT

cd "$workspace"
printf 'one\n' > README.md
printf '*.log\n' > .gitignore
printf 'ignored\n' > build.log
"$ges" init -q
test -f .geschichte/repo.edn
test "$("$ges" status --short)" = "?? .gitignore
?? README.md"
"$ges" config user.name Native-Smoke
"$ges" config user.email native@example.test
"$ges" add -A
"$ges" commit -q -m initial
test "$("$ges" log -1 --format=%s)" = "initial"
printf 'changed\n' > README.md
test "$("$ges" diff --name-status)" = $'M\tREADME.md'
"$ges" restore README.md

"$ges" branch feature
printf 'two\n' > README.md
"$ges" add README.md
"$ges" commit -q -m main-change
"$ges" checkout -q feature
test "$(cat README.md)" = "one"
"$ges" checkout -q main
test "$(cat README.md)" = "two"

mkdir -p src/nested
test "$("$ges" -C src/nested rev-parse --show-toplevel)" = "$workspace"

"$ges" worktree add "$agent" main
test "$(cat "$agent/README.md")" = "two"
printf 'agent\n' > "$agent/agent.txt"
"$ges" -C "$agent" add agent.txt
"$ges" -C "$agent" commit -q -m agent-change
"$ges" -C "$agent" workspace publish >/dev/null
test ! -f agent.txt
test -z "$("$ges" status --short)"
"$ges" workspace advance >/dev/null
test "$(cat agent.txt)" = "agent"
"$ges" worktree remove --force "$agent"

git -C "$native_source" init -q -b main
git -C "$native_source" config user.name Native-Smoke
git -C "$native_source" config user.email native@example.test
printf 'earlier\n' > "$native_source/native.txt"
git -C "$native_source" add native.txt
git -C "$native_source" commit -q -m earlier
printf 'from native git\n' > "$native_source/native.txt"
printf '(ns smoke)\n(defn used [] 1)\n(defn user [] (used) (map inc `[~used]))\n' > "$native_source/smoke.clj"
git -C "$native_source" add native.txt smoke.clj
git -C "$native_source" commit -q -m native-import
"$ges" clone -q "$native_source" "$local_clone"
test "$(cat "$local_clone/native.txt")" = "from native git"
test "$("$ges" -C "$local_clone" log -1 --format=%s)" = "native-import"
# The files of commits that were not checked out are loaded when they are read.
test "$("$ges" -C "$local_clone" show HEAD~1:native.txt)" = "earlier"
test "$("$ges" -C "$local_clone" code uses smoke/used | cut -d: -f1,2)" = "smoke.clj:3"
test "$("$ges" -C "$local_clone" code uses clojure.core/map | cut -d: -f1,2)" = "smoke.clj:3"
test "$("$ges" -C "$local_clone" code impact smoke/used | cut -d: -f1,2)" = "1 smoke.clj:3"
test "$("$ges" -C "$local_clone" code unused --all --since)" = 'smoke.clj:3: (defn user [] (used) (map inc `[~used])) ; never used'
test "$("$ges" -C "$local_clone" code changed HEAD~1 | tr '\n' ' ')" = "A smoke.clj:1: smoke A smoke.clj:2: smoke/used A smoke.clj:3: smoke/user "

printf '(ns api)\n(defmacro emit [] nil)\n(emit)\n(defn f [] (made) api/made (api/other))\n' > "$local_clone/api.clj"
test "$("$ges" -C "$local_clone" code definitions api/made)" = "api.clj:3: (emit) ; seems to define api/made"
test "$("$ges" -C "$local_clone" code impact api/emit | cut -d: -f1,2 | tr '\n' ' ')" = "1 api.clj:3 2 api.clj:4 "
rm "$local_clone/api.clj"

# What the code does: queries over the whole program, with the values followed.
printf '(ns web (:require [next.jdbc :as jdbc]))\n(defn find-by [db id] (jdbc/execute! db [(str "select " id)]))\n(defn page [{:keys [db params]}] (find-by db (:id params)))\n' > "$local_clone/web.clj"
if "$ges" -C "$local_clone" code check > "$local_clone/check.log"; then echo "code check found nothing" >&2; exit 1; fi
grep -q 'web.clj:2: web/find-by' "$local_clone/check.log"
grep -q 'params from web.clj:3: web/page' "$local_clone/check.log"
test "$("$ges" -C "$local_clone" code ask callers web/find-by)" = "web.clj:3: web/page"
test "$("$ges" -C "$local_clone" code ask '[:find ?code :in $ % ?name :where [?f :name ?name] (reaches ?code ?f)]' '"web/find-by"')" = "web.clj:3: web/page"
# The checks of a project are data too, and are read by the program itself.
printf '{:checks {:no-print {:about "Use the log." :query [:find ?code ?site :where [?l :name "clojure.core/println"] [?site :names ?l] [?site :in ?code]] :reports "(ns a) (defn f [] (println 1))" :passes "(ns a) (defn f [] 1)"}}}\n' > "$local_clone/lesart.edn"
printf '(ns b)\n(defn g [] (println 2))\n' > "$local_clone/b.clj"
"$ges" -C "$local_clone" code check > "$local_clone/check.log" || true
grep -q 'b.clj:2: b/g' "$local_clone/check.log"
rm "$local_clone/web.clj" "$local_clone/b.clj" "$local_clone/lesart.edn" "$local_clone/check.log"

# Other languages and documents. Each of these readers is tried, since what works
# on the JVM may still miss something in the image.
mkdir -p "$native_source/app" "$native_source/web" "$native_source/docs" "$native_source/src"
printf 'def helper(x):\n    return x\n' > "$native_source/app/model.py"
printf 'from app.model import helper\n\ndef main():\n    helper(2)\n' > "$native_source/main.py"
printf 'export function add(a: number) { return a }\n' > "$native_source/web/a.ts"
printf 'import { add } from "./a"\nexport const two = () => add(1)\n' > "$native_source/web/b.ts"
printf 'package q;\nclass A { void f() { g(); }\n void g() {} }\n' > "$native_source/A.java"
printf 'module ex.com/m\n' > "$native_source/go.mod"
printf 'package m\nfunc Foo() int { return Bar() }\nfunc Bar() int { return 1 }\n' > "$native_source/m.go"
printf '[package]\nname = "k"\n' > "$native_source/Cargo.toml"
printf 'pub fn one() {}\npub fn two() { one() }\n' > "$native_source/src/lib.rs"
printf '# Guide\n\nSee [[Plan#Costs]] and [main](../main.py), it calls `app.model.helper`.\n' > "$native_source/docs/guide.md"
printf -- '---\nstatus: draft\n---\n# Costs\n' > "$native_source/docs/Plan.md"
git -C "$native_source" add -A
git -C "$native_source" commit -q -m languages
polyglot="$local_clone/polyglot"
"$ges" clone -q "$native_source" "$polyglot"
uses() { "$ges" -C "$polyglot" code uses "$1" | cut -d: -f1,2 | tr '\n' ' '; }
test "$(uses app.model.helper)" = "docs/guide.md:1 main.py:1 main.py:3 "
test "$(uses web/a.add)" = "web/b.ts:1 web/b.ts:2 "
test "$(uses q.A.g)" = "A.java:2 "
test "$(uses ex.com/m.Bar)" = "m.go:2 "
test "$(uses k.one)" = "src/lib.rs:2 "
test "$(uses main.py)" = "docs/guide.md:1 "
test "$(uses docs/Plan.md#costs)" = "docs/guide.md:1 "
"$ges" -C "$polyglot" code history docs/Plan.md#property-status | grep -q "languages"
test -z "$("$ges" -C "$polyglot" code uses main.py 2>&1 >/dev/null)"
"$ges" -C "$polyglot" log -1 --format=%aI | grep -Eq '^20[0-9]{2}-'

# Beside Git, without an import, and what is not committed.
beside() { "$ges" -C "$native_source" code "$@" | tr '\n' ' '; }
printf 'def helper(x):\n    return x + 1\n' > "$native_source/app/model.py"
printf 'from app.model import helper\n\ndef test_it():\n    helper(2)\n' > "$native_source/test_model.py"
test "$(beside changed)" = "M app/model.py:1: app.model.helper A test_model.py:3: test_model.test_it "
test "$(beside affected --tests | cut -d: -f1,2)" = "0 test_model.py:3"
test "$(beside ask --python callers app.model.helper)" = "main.py: main.main test_model.py: test_model.test_it "
beside check --list --python | grep -q "weak-hash"
test "$(beside changed HEAD~1..HEAD -- src)" = "A src/lib.rs:1: k.one A src/lib.rs:2: k.two "
beside history app.model.helper | grep -q "languages"
git -C "$native_source" gc -q
test "$(beside uses smoke/used | cut -d: -f1,2)" = "smoke.clj:3"
test "$(git -C "$native_source" status --porcelain | tr '\n' ' ')" = " M app/model.py ?? test_model.py "

before="$("$ges" rev-parse HEAD)"
if "$ges" reset --merge HEAD >/dev/null 2>&1; then
  echo "unsupported reset unexpectedly succeeded" >&2
  exit 1
fi
test "$("$ges" rev-parse HEAD)" = "$before"
