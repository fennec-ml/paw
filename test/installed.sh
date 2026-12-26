#!/bin/sh
# The first program of the README, outside of this repository, with the package as it is installed and nothing left of its build. It has to answer as the README
# says. CI runs this, and it takes a minute.

set -eu
cd "$(dirname "$0")/.."
there=$(mktemp -d)
server=
trap '[ -z "$server" ] || kill "$server"; rm -rf "$there"' EXIT

# what stands first in the README between fences with this word
first() {
  awk -v fence="\`\`\`$1" '$0 == fence { on = 1; next } on && $0 == "```" { exit } on' README.md
}

mkdir "$there/source" "$there/hello"
echo '(lang dune 3.17)' > "$there/hello/dune-project"
first dune > "$there/hello/dune"
first ocaml > "$there/hello/hello.ml"
expected=$(awk '/^\$ curl localhost:4000/ { getline; print; exit }' README.md)

# as from the archive of a release, with what is not committed yet
state=$(git stash create)
git archive "${state:-HEAD}" | tar xf - -C "$there/source"
cd "$there/source"
dune build --root . --profile release --workspace release.workspace @install
if grep -n hunt _build/default/META.paw; then echo "whoever installs paw would get hunt" >&2; exit 1; fi
dune install --root . --profile release --prefix "$there/prefix" --display quiet
rm -rf "$there/source"
# what a switch of opam knows by itself
export OCAMLPATH="$there/prefix/lib${OCAMLPATH:+:$OCAMLPATH}"
export CAML_LD_LIBRARY_PATH="$there/prefix/lib/stublibs${CAML_LD_LIBRARY_PATH:+:$CAML_LD_LIBRARY_PATH}"

cd "$there/hello"
dune build --root . ./hello.exe
port=${PORT:-4650}
PAW_ENV=development PAW_PORT=$port ./_build/default/hello.exe > log 2>&1 &
server=$!
said=$(curl -fsS --retry 40 --retry-delay 1 --retry-connrefused "http://localhost:$port/users/7") || { cat log >&2; exit 1; }
[ "$said" = "$expected" ] || { echo "it said \"$said\", and the README says \"$expected\"" >&2; exit 1; }
echo "$said"
