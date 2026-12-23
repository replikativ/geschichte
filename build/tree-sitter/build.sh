#!/usr/bin/env bash
# Builds resources/geschichte/tree-sitter/parsers.wasm: tree-sitter and the
# grammars that Geschichte reads, as WebAssembly, which runs in the JVM. Only
# needed to change their versions or to add a grammar.
#
# Needs curl, tar and Zig 0.17.1, as `zig` or $ZIG.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
target=$here/../../resources/geschichte/tree-sitter/parsers.wasm
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
zig=${ZIG:-zig}
[ "$("$zig" version)" = 0.17.1 ] || { echo "Needs Zig 0.17.1" >&2; exit 1; }

fetch() { # directory url sha256
  mkdir "$work/$1"
  curl -fsSL -o "$work/$1.tgz" "$2"
  echo "$3  $work/$1.tgz" | sha256sum -c --quiet
  tar xzf "$work/$1.tgz" -C "$work/$1" --strip 1
}
fetch core https://github.com/tree-sitter/tree-sitter/archive/refs/tags/v0.26.6.tar.gz b4218185a48a791d4022ab3969709e271a70a0253e94792abbcf18d7fcf4291c
fetch python https://registry.npmjs.org/tree-sitter-python/-/tree-sitter-python-0.25.0.tgz 63b76b3fa8181fd79eaad4abcdb21e2babcb504dbfc7710a89934fa456d26096

# Without inlining: the JVM never compiles methods of more than 8,000 bytes, and
# the main loop of the parser would be one of 40,000.
cd "$work"
compile() { "$zig" cc --target=wasm32-wasi -O2 -fno-inline -DNDEBUG -Icore/lib/include -c "$@"; }
compile -Icore/lib/src core/lib/src/lib.c -o core.o
compile "$here/geschichte.c" -o geschichte.o
compile -Ipython/src python/src/parser.c -o python.o
compile -Ipython/src python/src/scanner.c -o python-scanner.o
"$zig" cc --target=wasm32-wasi -mexec-model=reactor -Wl,--strip-all -Wl,-z,stack-size=1048576 \
  -o parsers.wasm ./*.o
mkdir -p "$(dirname "$target")"
cp parsers.wasm "$target"
chmod 644 "$target"
ls -l "$target"
