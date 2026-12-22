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

before="$("$ges" rev-parse HEAD)"
if "$ges" reset --merge HEAD >/dev/null 2>&1; then
  echo "unsupported reset unexpectedly succeeded" >&2
  exit 1
fi
test "$("$ges" rev-parse HEAD)" = "$before"
