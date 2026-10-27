#!/usr/bin/env bash
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$repo_root"

find . -type f \
  ! -path './.git/*' \
  ! -path './output/runtime/*' \
  ! -name 'MANIFEST.sha256' \
  -print0 \
  | LC_ALL=C sort -z \
  | xargs -0 shasum -a 256 > MANIFEST.sha256

echo "Updated MANIFEST.sha256"
