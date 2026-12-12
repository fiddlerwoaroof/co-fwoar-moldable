#!/usr/bin/env bash
# The framework running by itself, in a real browser: an empty project served by
# co.fwoar.moldable.run, and headless Chrome driven by test/browser.mjs — the designer on
# a fresh project, and data imported through the page.
#
#   test/run-browser.sh
#
# Needs Chrome ($CHROME, else the macOS application), node 22+, the clojure CLI.
set -euo pipefail
cd "$(dirname "$0")/.."
PORT="${MOLDABLE_E2E_PORT:-18793}"
project="$(mktemp -d)"
log="$(mktemp)"
cleanup() { [ -n "${pid:-}" ] && kill "$pid" 2>/dev/null || true; rm -rf "$project" "$log"; }
trap cleanup EXIT
# (the checks drive the designer and the editors as their owner would: checking is off)
clojure -M:run "$project" "$PORT" --no-auth >"$log" 2>&1 &
pid=$!
for _ in $(seq 1 300); do curl -s -o /dev/null "http://127.0.0.1:$PORT/api/ui" && break; sleep 0.2; done
curl -s -o /dev/null "http://127.0.0.1:$PORT/api/ui" || { echo "the server did not start:"; tail -20 "$log"; exit 1; }
# The server's log of a run that failed is kept and named: it is the evidence. When the
# browser gave no answer (the test's status 3; test/cdp.mjs bounds every wait) the
# server's threads are written to it first; the test itself asks for them when a wait in
# the page runs out.
status=0
node test/browser.mjs "http://127.0.0.1:$PORT" || status=$?
if [ "$status" = 3 ]; then
  # (the JVM that listens on the port: "$pid" may be a script that started it)
  for jvm in $(lsof -ti "tcp:$PORT" -sTCP:LISTEN 2>/dev/null); do kill -QUIT "$jvm" 2>/dev/null || true; done
  sleep 2
fi
if [ "$status" != 0 ]; then
  kept="$(mktemp "${TMPDIR:-/tmp}/moldable-e2e-server-log.XXXXXX")"
  cp "$log" "$kept"
  echo "the server's log is kept: $kept"
fi
exit "$status"
