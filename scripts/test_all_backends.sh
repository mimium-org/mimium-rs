#!/usr/bin/env bash
# Run the whole test suite on the VM and wasm backends at the same time.
#
# Tests must not share a process because of the session globals, so each backend
# runs in its own process with a single test thread.
#
# Usage: scripts/test_all_backends.sh [extra `cargo test` arguments]
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")/.."

log_dir="$(mktemp -d)"
trap 'rm -rf "$log_dir"' EXIT

run_backend() {
  local backend="$1"
  shift
  MIMIUM_BACKEND="$backend" cargo test "$@" -- --test-threads=1 >"$log_dir/$backend.log" 2>&1
}

# Print a finished backend's log, folded when running on GitHub Actions.
report_backend() {
  local backend="$1" status="$2"
  echo "::group::$backend backend"
  cat "$log_dir/$backend.log"
  echo "::endgroup::"
  if [ "$status" -ne 0 ]; then
    echo "::error::$backend backend tests failed"
  fi
}

# Build first so that the two processes do not compete for the build lock.
cargo test --no-run "$@"

run_backend vm "$@" &
vm_pid=$!
run_backend wasm "$@" &
wasm_pid=$!

vm_status=0
wasm_status=0
wait "$vm_pid" || vm_status=$?
wait "$wasm_pid" || wasm_status=$?

report_backend vm "$vm_status"
report_backend wasm "$wasm_status"

[ "$vm_status" -eq 0 ] && [ "$wasm_status" -eq 0 ]
