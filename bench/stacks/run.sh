#!/usr/bin/env bash
# Builds the servers of the README and measures each with the same load, one at a time. Runs with the bash 3.2 of macOS as well.
#
#   ./run.sh                 all of them
#   ./run.sh paw go          only these
#   SECONDS_EACH=3 ./run.sh  shorter, and less reliable
#   CORES=1 ./run.sh         each server on one core
#   HTTPS=yes ./run.sh paw go node   over HTTPS, for those that speak it by themselves here
#   BUILD=no ./run.sh        with what is built already: building asks the registries of the others for their packages
set -uo pipefail
cd "$(dirname "$0")"
here=$PWD
root=$(cd ../.. && pwd)
port=${PORT:-8080}
threads=${THREADS:-4}
connections=${CONNECTIONS:-256}
each=${SECONDS_EACH:-10}
cores=${CORES:-$(getconf _NPROCESSORS_ONLN)}
export CORES=$cores
url=http://127.0.0.1:$port
work=$(mktemp -d)
if [ "${HTTPS:-no}" = yes ]; then
  url=https://localhost:$port
  export CERT=$work/cert.pem KEY=$work/key.pem PAW_HTTP_PORT=$((port + 1))
  openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -days 2 -subj /CN=localhost -keyout "$KEY" -out "$CERT" 2>/dev/null || exit 1
fi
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
    paw) (cd "$root" && dune build --release --workspace release.workspace ./bench/stacks/paw/server.exe) ;;
    go) (cd go && go build -o server .) ;;
    rust) (cd rust && cargo build --release -q) ;;
    node) (cd node && npm install --silent --no-audit --no-fund >/dev/null) ;;
    elixir) (cd elixir && mix deps.get >/dev/null && MIX_ENV=prod mix compile >/dev/null) ;;
    *) echo "there is no $1 here" >&2; return 1 ;;
  esac
}

run() {
  case $1 in
    paw) PAW_ENV=production PAW_HOST=127.0.0.1 PAW_PORT=$port PAW_PARALLELISM=$cores exec "$root/_build/default/bench/stacks/paw/server.exe" ;;
    go) GOMAXPROCS=$cores PORT=$port exec go/server ;;
    rust) PORT=$port exec rust/target/release/paw-bench-rust ;;
    node) cd node && PORT=$port exec node server.js ;;
    elixir) cd elixir && MIX_ENV=prod ERL_FLAGS="+S $cores" PORT=$port exec mix run --no-halt ;;
  esac
}

answers() { curl -fsk -o /dev/null "$url/plaintext"; }
http1() { wrk -t"$threads" -c"$connections" -d"$1s" "${@:2}" 2>/dev/null | awk '/Requests\/sec/ { printf "%.0f", $2 }'; }
alone() { wrk -t1 -c1 -d"$1s" "${@:2}" 2>/dev/null | awk '/Requests\/sec/ { printf "%.0f", $2 }'; }
# wrk does not know HTTP/2: 100 requests at a time on each of 16 connections
http2() { "$here/load/load" -seconds "$1" -connections 16 -streams 100 "$2"; }

# the seconds of processor that the server and its workers have used so far
used() {
  local pids="$server $(pgrep -P "$server" | tr '\n' ' ')"
  if [ -r /proc/self/stat ]; then
    for pid in $pids; do cat "/proc/$pid/stat" 2>/dev/null; done | awk -v hz="$(getconf CLK_TCK)" '{ sub(/.*\) /, ""); sum += $12 + $13 } END { print sum / hz }'
  else
    ps -o time= -p "$(echo $pids | tr ' ' ',')" | awk -F: '{ s = 0; for (i = 1; i <= NF; i++) s = s * 60 + $i; sum += s } END { print sum }'
  fi
}

# requests per second, and the microseconds of processor that each takes, which hardly depend on what else the machine does
measure() {
  local how=$1 before rate
  shift
  "$how" 1 "$@" >/dev/null 2>&1 # warm up
  before=$(used)
  rate=$("$how" "$each" "$@" 2>/dev/null)
  awk -v rate="${rate:-0}" -v used="$(echo "$(used) $before" | awk '{ print $1 - $2 }')" -v each="$each" \
    'BEGIN { if (rate > 0) printf " %9d %5.2f", rate, used * 1e6 / (rate * each); else printf " %9s %5s", "-", "" }'
}

if answers; then echo "something runs on port $port already: PORT=… takes another" >&2; exit 1; fi
(cd load && go build -o load .) || exit 1
[ $# -gt 0 ] || set -- go rust node elixir paw

echo "requests per second, and microseconds of processor for each: $each s each, $connections connections, servers on $cores of $(getconf _NPROCESSORS_ONLN) cores"
printf '%-8s %15s %15s %15s %15s %15s %15s\n' "" "one client" plaintext browser page "16 in one" HTTP/2
for stack; do
  [ "${BUILD:-yes}" = no ] || build "$stack" || { echo "$stack: not built"; continue; }
  (run "$stack") >"$work/$stack.log" 2>&1 &
  server=$!
  for _ in $(seq 80); do answers && break; sleep 0.25; done
  if ! answers; then echo "$stack: does not start"; tail -5 "$work/$stack.log"; stop; continue; fi
  printf '%-8s' "$stack"
  measure alone "$url/plaintext"
  measure http1 "$url/plaintext"
  measure http1 -s browser.lua "$url/plaintext"
  measure http1 "$url/page"
  measure http1 -s pipeline.lua "$url/plaintext"
  if [ "${HTTPS:-no}" = no ] && curl -fs --http2-prior-knowledge -o /dev/null "$url/plaintext"; then measure http2 "$url/plaintext"; else printf ' %9s' -; fi
  echo
  stop
done
