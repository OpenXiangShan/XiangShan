#!/usr/bin/env bash
set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
export NOOP_HOME=$(cd "$script_dir/../.." && pwd)
trace_dir="$(dirname "$NOOP_HOME")/traceext-source/OpenTrace"
trace_revision=6b6acd3a46359d0f9f603db28494f79ad3d1015a
difftest_revision=ffc83021e3b3ea18139b93717468c96689ff1ff2

if [[ ! -e "$trace_dir" ]]; then
  mkdir -p "$(dirname "$trace_dir")"
  proxychains -q git clone --no-checkout git@github.com:wissygh/OpenTrace.git "$trace_dir"
  git -C "$trace_dir" checkout --detach "$trace_revision"
fi

apply_dependency_patch() {
  local repository=$1 revision=$2 patch_file=$3
  if [[ "$(git -C "$repository" rev-parse HEAD)" != "$revision" ]]; then
    printf 'Expected %s at %s. Prepare that revision before applying the patch.\n' \
      "$repository" "$revision" >&2
    exit 1
  fi
  if git -C "$repository" apply --reverse --check "$patch_file" 2>/dev/null; then
    printf 'Already applied: %s\n' "$patch_file"
  else
    git -C "$repository" apply --check "$patch_file"
    git -C "$repository" apply "$patch_file"
  fi
}

apply_dependency_patch "$trace_dir" "$trace_revision" \
  "$script_dir/patches/opentrace-kunminghu-v3.patch"
apply_dependency_patch "$NOOP_HOME/difftest" "$difftest_revision" \
  "$script_dir/patches/difftest-remote-bitbang.patch"
