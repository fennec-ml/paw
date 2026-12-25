#!/usr/bin/env bash
# Builds the servers of the README and measures each with the same load, one at a time. Runs with the bash 3.2 of macOS as well.
#
#   ./run.sh                 all of them
#   ./run.sh paw go          only these
#   SECONDS_EACH=3 ./run.sh  shorter, and less reliable
#   BUILD=no ./run.sh        with what is built already: building asks the registries of the others for their packages
set -uo pipefail
cd "$(dirname "$0")"
here=$PWD
root=$(cd ../.. && pwd)
port=${PORT:-8080}
threads=${THREADS:-4}
connections=${CONNECTIONS:-256}
each=${SECONDS_EACH:-10}
url=http://127.0.0.1:$port
work=$(mktemp -d)
server=

# only what was started here, with its workers
stop() {
  [ -n "$server" ] || return 0
  pkill -TERM -P "$server" 2>/dev/null
  kill -TERM "$server" 2>/dev/null
  for _ in 1 2 3 4 5 6 7 8 9 10; do kill -0 "$server" 2>/dev/null || break; sleep 0.2; done
  pkill -KILL -P "$server" 2>/dev/null
  kill -KILL "$server" 2>/dev/null
  wait "$server" 2>/dev/null
  server=
}
trap 'stop; rm -rf "$work"' EXIT
trap 'exit 130' INT TERM

build() {
  case $1 in
    paw) (cd "$root" && dune build --release ./bench/stacks/paw/server.exe) ;;
    go) (cd go && go build -o server .) ;;
    rust) (cd rust && cargo build --release -q) ;;
    node) (cd node && npm install --silent --no-audit --no-fund >/dev/null) ;;
    elixir) (cd elixir && mix deps.get >/dev/null && MIX_ENV=prod mix compile >/dev/null) ;;
    *) echo "there is no $1 here" >&2; return 1 ;;
  esac
}

run() {
  case $1 in
    paw) PAW_ENV=production PAW_HOST=127.0.0.1 PAW_PORT=$port exec "$root/_build/default/bench/stacks/paw/server.exe" ;;
    go) PORT=$port exec go/server ;;
    rust) PORT=$port exec rust/target/release/paw-bench-rust ;;
    node) cd node && PORT=$port exec node server.js ;;
    elixir) cd elixir && MIX_ENV=prod PORT=$port exec mix run --no-halt ;;
  esac
}

answers() { curl -fs -o /dev/null "$url/plaintext"; }
http1() { wrk -t"$threads" -c"$connections" -d"$1s" "${@:2}" 2>/dev/null | awk '/Requests\/sec/ { printf "%.0f", $2 }'; }
# wrk does not know HTTP/2: 100 requests at a time on each of 16 connections
http2() { "$here/load/load" -seconds "$1" -connections 16 -streams 100 "$2"; }

measure() {
  local how=$1
  shift
  "$how" 1 "$@" >/dev/null 2>&1 # warm up
  printf ' %10s' "$("$how" "$each" "$@" 2>/dev/null || echo -)"
}

if answers; then echo "something runs on port $port already: PORT=… takes another" >&2; exit 1; fi
(cd load && go build -o load .) || exit 1
[ $# -gt 0 ] || set -- go rust node elixir paw

echo "requests per second, $each s each, $connections connections, $(getconf _NPROCESSORS_ONLN) cores shared with the load"
printf '%-8s %10s %10s %10s %10s %10s\n' "" plaintext json browser "16 in one" HTTP/2
for stack; do
  [ "${BUILD:-yes}" = no ] || build "$stack" || { echo "$stack: not built"; continue; }
  (run "$stack") >"$work/$stack.log" 2>&1 &
  server=$!
  for _ in $(seq 80); do answers && break; sleep 0.25; done
  if ! answers; then echo "$stack: does not start"; tail -5 "$work/$stack.log"; stop; continue; fi
  printf '%-8s' "$stack"
  measure http1 "$url/plaintext"
  measure http1 "$url/json"
  measure http1 -s browser.lua "$url/plaintext"
  measure http1 -s pipeline.lua "$url/plaintext"
  if curl -fs --http2-prior-knowledge -o /dev/null "$url/plaintext"; then measure http2 "$url/plaintext"; else printf ' %10s' -; fi
  echo
  stop
done
