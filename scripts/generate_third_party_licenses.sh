#!/usr/bin/env bash
# Write the license notices of everything linked into the release binaries of a target.
#
# Requires cargo-about (see "Third-party licenses" in Development.md).
#
# Usage: scripts/generate_third_party_licenses.sh <target triple> <output directory>
set -euo pipefail

if [ "$#" -ne 2 ]; then
  echo "usage: $0 <target triple> <output directory>" >&2
  exit 2
fi

target="$1"
mkdir -p "$2"
output_dir="$(cd "$2" && pwd)"
cd "$(dirname "${BASH_SOURCE[0]}")/.."

warnings="$(mktemp)"
trap 'rm -f "$warnings"' EXIT

# mimium-bintools depends on every binary and plugin that the release contains.
status=0
cargo about generate \
  --manifest-path crates/bin/mimium-bintools/Cargo.toml \
  --config about.toml \
  --target "$target" \
  --locked \
  --fail \
  --output-file "$output_dir/THIRD_PARTY_LICENSES.txt" \
  about.hbs 2>"$warnings" || status=$?
cat "$warnings" >&2
if [ "$status" -ne 0 ]; then
  exit "$status"
fi

# cargo-about only warns when a notice is missing or differs from the reviewed one in about.toml.
if grep -q WARN "$warnings"; then
  echo "error: some license notices need a review, see the warnings above" >&2
  exit 1
fi

# The standard library is linked statically too, and the toolchain ships its notices.
cp "$(rustc --print sysroot)/share/doc/rust/COPYRIGHT-library.html" \
  "$output_dir/COPYRIGHT-rust-library.html"
