#!/usr/bin/env python3
"""Prepare known DiffTest PGO recipes for the CI per-hart BOLT driver."""

import argparse
import difflib
import hashlib
import json
from pathlib import Path
import subprocess
import sys


PATCH = Path(__file__).resolve().with_name("pgo-per-hart-compat.patch")


def git(directory, *args):
    return subprocess.run(["git", "-C", str(directory), *args],
                          text=True, capture_output=True)


def revision(directory):
    result = git(directory, "rev-parse", "HEAD")
    if result.returncode:
        raise ValueError(result.stderr.strip())
    return result.stdout.strip()


def digest(data):
    return hashlib.sha256(data).hexdigest()


def write_manifest(path, data):
    pending = path.with_suffix(".json.tmp")
    pending.write_text(json.dumps(data, indent=2) + "\n")
    pending.replace(path)


def prepare(root, output, workflow_sha):
    root, output = root.resolve(), output.resolve()
    difftest = root / "difftest"
    recipe = difftest / "pgo.mk"
    before = recipe.read_bytes()
    patch = PATCH.read_bytes()
    # DiffTest #1102 pins both the perf and instrumentation training runs.
    # Keep exact context checks for both versions of the recipe.
    if b"PGO_RUN = sh scripts/pgo/run_pinned.sh $(PGO_THREADS)" in before.splitlines():
        patch = patch.replace(b"$(PGO_TARGET).pre-bolt $(PGO_RUN_OPT)",
                              b"$(PGO_RUN) $(PGO_TARGET).pre-bolt $(PGO_RUN_OPT)")
        patch = patch.replace(b"($(PGO_DIR)/emu.instrumented $(PGO_RUN_OPT)",
                              b"($(PGO_RUN) $(PGO_DIR)/emu.instrumented $(PGO_RUN_OPT)")
    patch_sha = digest(patch)

    def apply_patch(*flags):
        return subprocess.run(["git", "-C", str(difftest), "apply", *flags, "-"],
                              input=patch.decode(), text=True, capture_output=True)

    data = {
        "workflow_sha": workflow_sha,
        "source_commit": revision(root),
        "difftest_commit": revision(difftest),
        "before_sha256": digest(before),
        "patch_sha256": patch_sha,
        "scope": "PGO build recipe compatibility; EMU build and training are not validated here.",
    }
    manifest = output / "manifest.json"
    if manifest.exists():
        previous = json.loads(manifest.read_text())
        identity = ("workflow_sha", "source_commit", "difftest_commit", "patch_sha256")
        if (previous.get("status") in ("patched", "native") and
                all(previous.get(key) == data[key] for key in identity) and
                previous.get("after_sha256") == digest(before)):
            print("PGO compatibility already prepared; keeping original evidence: " + str(manifest))
            return
        raise ValueError("Existing evidence does not match this source/tool state; use a fresh output directory")

    output.mkdir(parents=True, exist_ok=True)
    (output / "pgo.mk.before").write_bytes(before)
    changed = False
    try:
        # A reverse dry run recognizes the exact supported recipe, not variable names in comments.
        native = apply_patch("--reverse", "--check")
        if native.returncode == 0:
            data["status"] = "native"
        else:
            check = apply_patch("--check")
            if check.returncode:
                raise ValueError("Unsupported DiffTest PGO recipe; no source changes made. " + check.stderr.strip())
            applied = apply_patch()
            if applied.returncode:
                raise ValueError("Cannot apply PGO compatibility patch: " + applied.stderr.strip())
            changed = True
            verified = apply_patch("--reverse", "--check")
            if verified.returncode:
                raise ValueError("Patched PGO recipe failed verification: " + verified.stderr.strip())
            data["status"] = "patched"
        after = recipe.read_bytes()
        actual_diff = "".join(difflib.unified_diff(
            before.decode().splitlines(True), after.decode().splitlines(True),
            fromfile="a/pgo.mk", tofile="b/pgo.mk"))
        (output / "applied.patch").write_text(actual_diff)
        data["after_sha256"] = digest(after)
        write_manifest(manifest, data)
    except Exception as error:
        if changed:
            recipe.write_bytes(before)
        data.update(status="failed", error=str(error), after_sha256=digest(recipe.read_bytes()))
        write_manifest(manifest, data)
        raise
    print("PGO compatibility " + data["status"] + ": " + str(manifest))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--xiangshan-dir", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    parser.add_argument("--workflow-sha", required=True)
    args = parser.parse_args()
    try:
        prepare(args.xiangshan_dir, args.output_dir, args.workflow_sha)
    except (OSError, ValueError) as error:
        print("PGO compatibility failed: " + str(error), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
