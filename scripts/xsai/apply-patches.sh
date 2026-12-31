#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
apply_patch_once() {
  local repo=$1 patch="$PWD/scripts/xsai/$2.patch"
  if ! git -C "$repo" apply --reverse --check "$patch" 2>/dev/null; then
    git -C "$repo" apply "$patch"
  fi
}
apply_patch_once XSAICache cache
