#!/usr/bin/env bash
#
# Runs `smear-reactor/examples/soak.rs`, server and load, and watches the server.
#
#   smear-reactor/soak/run.sh <connections> <seconds>
#
# Every 10 s it reads the server's resident memory and its open descriptors from `/proc`, so it runs
# on Linux alone. It fails when
#   - either passes the largest value of the first five minutes by 10%;
#   - the load fails: a wrong answer, no answer, or fewer than 95% of the connections served;
#   - the server does not exit with 0 within 20 s of the end of its input, or leaves a
#     `smear-spool-*` directory behind.
# A run of five minutes or less has no sample to hold against the first five, and judges the rest
# alone. The series is printed, whatever happened.

set -euo pipefail

connections=${1:?usage: run.sh <connections> <seconds>}
seconds=${2:?usage: run.sh <connections> <seconds>}
baseline=300

ulimit -n 65536
cargo build --release -p smear-reactor --example soak
binary=${CARGO_TARGET_DIR:-target}/release/examples/soak

# The server's temporary files, its spool among them, go into a directory of this run.
work=$(mktemp -d)
export TMPDIR=$work
mkfifo "$work/input"
server=
load=
cleanup() {
  [ -z "$load" ] || kill "$load" 2>/dev/null || true
  [ -z "$server" ] || kill -9 "$server" 2>/dev/null || true
}
trap cleanup EXIT

"$binary" serve 0 <"$work/input" >"$work/server.log" 2>&1 &
server=$!
# Its standard input stays open for as long as this script holds it.
exec 3>"$work/input"

port=
for _ in $(seq 300); do
  port=$(sed -n 's/^listening on 127\.0\.0\.1:\([0-9]*\)$/\1/p' "$work/server.log")
  [ -n "$port" ] && break
  kill -0 "$server" 2>/dev/null || break
  sleep 0.1
done
if [ -z "$port" ]; then
  cat "$work/server.log"
  echo "error: the server did not start" >&2
  exit 1
fi

"$binary" load "$port" "$connections" "$seconds" 3>&- &
load=$!

start=$SECONDS
samples=$work/series
: >"$samples"
while kill -0 "$load" 2>/dev/null && kill -0 "$server" 2>/dev/null; do
  sleep 10
  # A server that has ended has neither, and is told of below.
  rss=$(awk '/^VmRSS:/ { print $2 }' "/proc/$server/status") || break
  descriptors=$(ls "/proc/$server/fd" | wc -l) || break
  [ -n "$rss" ] || break
  echo "$((SECONDS - start)) $rss $descriptors" >>"$samples"
  echo "at $((SECONDS - start)) s: ${rss} KiB resident, ${descriptors} descriptors"
done

failed=0
fail() {
  echo "error: $1" >&2
  failed=1
}

kill -0 "$server" 2>/dev/null || fail "the server ended while it was loaded"
wait "$load" || fail "the load failed"
load=

# The end of the input stops the server.
exec 3>&-
for _ in $(seq 200); do
  kill -0 "$server" 2>/dev/null || break
  sleep 0.1
done
if kill -0 "$server" 2>/dev/null; then
  fail "the server still runs 20 s after the end of its input"
else
  wait "$server" || fail "the server exited with $?"
  server=
fi
cat "$work/server.log"

left=$(find "$work" -maxdepth 1 -name 'smear-spool-*')
[ -z "$left" ] || fail "a spool directory is left: $left"

echo "seconds  resident (KiB)  descriptors"
cat "$samples"

awk -v baseline="$baseline" -v seconds="$seconds" '
  $1 <= baseline { if ($2 > rss) rss = $2; if ($3 > fds) fds = $3; next }
  {
    later++
    if ($2 > rss * 1.1) { print "memory at " $1 " s: " $2 " KiB, and " rss " at first"; bad = 1 }
    if ($3 > fds * 1.1) { print "descriptors at " $1 " s: " $3 ", and " fds " at first"; bad = 1 }
  }
  END {
    if (NR < int(seconds / 20)) { print "only " NR " samples were taken"; bad = 1 }
    if (seconds >= baseline + 60 && !later) { print "no sample came after the first " baseline " s"; bad = 1 }
    exit bad
  }
' "$samples" || fail "the series failed"

exit "$failed"
