#!/usr/bin/env bash
#
# Runs one of the scripts beside this file against the audit server. It is how they are run, by the
# workflow and by hand alike:
#
#     smear-reactor/oracles/run.sh http-audit | ws-client | sse-client | shutdown | upload-cases
#
# It installs what `package-lock.json` pins, builds the example `audit_server`, starts it, waits
# until it answers, gives the script its URL, stops it and prints its log. `shutdown` is given the
# program instead, and starts the server itself.
#
# It fails when the script does, when the script printed no number of cases, when the build left no
# program, when the server did not answer, and when the server did not end with 0 once its input
# was closed.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
name=${1:?usage: run.sh <script>}
name=${name%.mjs}
script=$here/$name.mjs
if [ ! -f "$script" ]; then
  echo "error: there is no script $script" >&2
  exit 1
fi

cd "$here"
# npm writes `node_modules/.package-lock.json` when it installs.
if [ ! node_modules/.package-lock.json -nt package-lock.json ]; then
  npm ci --ignore-scripts
fi

cargo build --manifest-path "$root/Cargo.toml" -p smear-reactor --example audit_server
target=$(cargo metadata --manifest-path "$root/Cargo.toml" --no-deps --format-version 1 |
  node -p 'JSON.parse(require("node:fs").readFileSync(0)).target_directory')
server=$target/debug/examples/audit_server
if [ ! -x "$server" ]; then
  echo "error: the build left no program at $server" >&2
  exit 1
fi

work=$(mktemp -d)
pid=
cleanup() {
  if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
    kill -9 "$pid" 2>/dev/null || true
  fi
  if [ -f "$work/server.log" ]; then
    echo "--- the server's log"
    cat "$work/server.log"
  fi
  rm -rf "$work"
}
trap cleanup EXIT

status=0
if [ "$name" = shutdown ]; then
  node "$script" "$server" 2>&1 | tee "$work/script.log" || status=$?
else
  port=$(node -e '
    const server = require("node:net").createServer();
    server.listen(0, "127.0.0.1", () => {
      console.log(server.address().port);
      server.close();
    });
  ')
  url=http://127.0.0.1:$port/graphql
  # The server stops when its input ends, so the input is a pipe that this shell holds open.
  mkfifo "$work/input"
  "$server" "$port" <"$work/input" >"$work/server.log" 2>&1 &
  pid=$!
  exec 3>"$work/input"

  answered=
  for _ in $(seq 30); do
    kill -0 "$pid" 2>/dev/null || break
    if curl --silent --fail --max-time 1 -H 'content-type: application/json' \
      --data '{"query":"{ hello }"}' "$url" >/dev/null; then
      answered=yes
      break
    fi
    sleep 1
  done
  if [ -z "$answered" ]; then
    echo "error: the server did not answer at $url" >&2
    exit 1
  fi

  node "$script" "$url" 3>&- 2>&1 | tee "$work/script.log" || status=$?

  exec 3>&-
  # 5 s of grace, and time for the rest.
  for _ in $(seq 100); do
    kill -0 "$pid" 2>/dev/null || break
    sleep 0.1
  done
  if kill -0 "$pid" 2>/dev/null; then
    echo "error: the server did not end within 10 s of the end of its input" >&2
    exit 1
  fi
  code=0
  wait "$pid" || code=$?
  if [ "$code" -ne 0 ]; then
    echo "error: the server ended with $code" >&2
    status=1
  fi
fi

if ! grep -Eq '^cases: [1-9][0-9]*$' "$work/script.log"; then
  echo "error: $name printed no number of cases" >&2
  status=1
fi
exit "$status"
