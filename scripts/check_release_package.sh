#!/usr/bin/env bash
# Check that the mimium-cli of a release package finds the plugins next to it.
#
# Only the sampler is checked, because the MIDI plugin needs a MIDI system, which
# CI runners may not have, and mimium-cli contains the GUI plugin itself.
#
# Usage: scripts/check_release_package.sh <package directory>
set -euo pipefail

package_dir="$1"
expected="Loaded plugin: mimium-symphonia"

work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir"' EXIT
echo 'fn dsp(){ 0.0 }' >"$work_dir/silence.mmm"

log="$(RUST_LOG=info "$package_dir/mimium-cli" --no-gui --backend vm --times 1 \
  --output "$work_dir/out.csv" "$work_dir/silence.mmm" 2>&1)" || {
  echo "$log"
  echo "mimium-cli of $package_dir failed" >&2
  exit 1
}

if [[ "$log" != *"$expected"* ]]; then
  echo "$log"
  echo "mimium-cli did not load the plugins in $package_dir" >&2
  exit 1
fi
