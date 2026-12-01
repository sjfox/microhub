#!/usr/bin/env bash
# Fails if the version numbers in the repository disagree.
# Usage: tools/check-version.sh [expected-tag]   e.g. tools/check-version.sh v2.1.0
set -euo pipefail
cd "$(dirname "$0")/.."
r=$(sed -n 's/^MICROHUB_VERSION <- "\(.*\)"/\1/p' R/version.R)
pkg=$(sed -n 's/^  "version": "\(.*\)",/\1/p' package.json | head -1)
tauri=$(sed -n 's/^  "version": "\(.*\)",/\1/p' src-tauri/tauri.conf.json | head -1)
cargo=$(sed -n 's/^version = "\(.*\)"/\1/p' src-tauri/Cargo.toml | head -1)
echo "R/version.R=$r package.json=$pkg tauri.conf.json=$tauri Cargo.toml=$cargo"
status=0
for v in "$pkg" "$tauri" "$cargo"; do
  [ "$v" = "$r" ] || { echo "::error::version mismatch: expected $r, found $v"; status=1; }
done
if [ $# -ge 1 ] && [ "$1" != "v$r" ]; then
  echo "::error::tag $1 does not match R/version.R (v$r)"; status=1
fi
exit $status
