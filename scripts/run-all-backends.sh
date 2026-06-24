#!/usr/bin/env bash
#
# Run the bloodhound test suite against every search backend in parallel.
#
# Builds the test binary ONCE and then invokes it once per backend with a
# different ES_TEST_SERVER. Doing it this way (rather than N concurrent
# `cabal test` runs) avoids corrupting the shared `dist-newstyle` build
# directory, and is faster because the binary is compiled a single time.
#
# The docker-compose backends must already be running; see AGENTS.md for
# `make compose-detach-up`.
#
# Usage:
#   scripts/run-all-backends.sh                # all backends
#   scripts/run-all-backends.sh es7 os1        # a subset
#   scripts/run-all-backends.sh -- -m "query"  # extra hspec options after --
#
# Backend name -> ES_TEST_SERVER port mapping:
#   es7 -> 9200   es8 -> 9201   es9 -> 9202
#   os1 -> 9203   os2 -> 9204   os3 -> 9205

set -u

port_for() {
  case "$1" in
    es7) echo "9200" ;;
    es8) echo "9201" ;;
    es9) echo "9202" ;;
    os1) echo "9203" ;;
    os2) echo "9204" ;;
    os3) echo "9205" ;;
    *)   echo "" ;;
  esac
}

all_backends=(es7 es8 es9 os1 os2 os3)

# --- Parse args: backend names until '--', then hspec options. ---
backends=()
hspec_args=()
saw_sep=0
for arg in "$@"; do
  if [ "$arg" = "--" ]; then
    saw_sep=1
  elif [ "$saw_sep" = "1" ]; then
    hspec_args+=("$arg")
  else
    backends+=("$arg")
  fi
done
# default: run everything
if [ "${#backends[@]}" -eq 0 ]; then
  backends=("${all_backends[@]}")
fi

# --- Build the test binary once. ---
echo "==> Building test binary (once)..."
if ! cabal build --enable-tests bloodhound-tests; then
  echo "ERROR: build failed" >&2
  exit 2
fi

echo "==> Resolving test binary path..."
BIN="$(cabal list-bin bloodhound-tests 2>/dev/null | head -1)"
if [ -z "$BIN" ] || [ ! -x "$BIN" ]; then
  echo "ERROR: could not resolve a runnable test binary via 'cabal list-bin bloodhound-tests'" >&2
  echo "       (got: '$BIN')" >&2
  exit 2
fi
echo "    $BIN"

tmpdir="$(mktemp -d)"
trap 'rm -rf "$tmpdir"' EXIT

run_one() {
  local name="$1" url="$2" log="$3"
  ES_TEST_SERVER="$url" "$BIN" ${hspec_args[@]+"${hspec_args[@]}"} >"$log" 2>&1
  echo "$?" >"$log.exit"
}

# --- Launch every requested backend in parallel. ---
pids=()
for b in "${backends[@]}"; do
  port="$(port_for "$b")"
  if [ -z "$port" ]; then
    echo "WARN: unknown backend '$b' (expected: ${all_backends[*]}), skipping" >&2
    continue
  fi
  url="http://localhost:${port}"
  log="$tmpdir/${b}.log"
  echo "==> Running $b ($url)..."
  run_one "$b" "$url" "$log" &
  pids+=("$!")
done

# --- Wait for all runs to finish (don't abort on a failing one). ---
for pid in "${pids[@]}"; do
  wait "$pid" || true
done

# --- Aggregate a summary table. ---
# hspec prints two summary lines ("Finished in ..." then "N examples, ...");
# join them so the table shows the counts.
summary_line() {
  awk '/Finished in/{f=$0; getline n; print f" "n; exit}' "$1" 2>/dev/null
}

overall=0
printf '\n==================== SUMMARY ====================\n'
printf '%-6s %-10s %s\n' "BACKEND" "STATUS" "RESULT"
for b in "${backends[@]}"; do
  port="$(port_for "$b")"
  [ -z "$port" ] && continue
  exitf="$tmpdir/${b}.log.exit"
  code="$(cat "$exitf" 2>/dev/null || echo "?")"
  summary="$(summary_line "$tmpdir/${b}.log")"
  [ -n "$summary" ] || summary="(no hspec summary; see log)"
  if [ "$code" = "0" ]; then
    status="PASS"
  else
    status="FAIL($code)"
    overall=1
  fi
  printf '%-6s %-10s %s\n' "$b" "$status" "$summary"
done
printf '================================================\n'
echo "Per-backend logs: $tmpdir/{es7,es8,es9,os1,os2,os3}.log"

exit "$overall"
