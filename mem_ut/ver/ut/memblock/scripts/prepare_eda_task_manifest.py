#!/usr/bin/env python3
"""校验多配置清单，只生成本地规范化输入，不执行远端任务。"""
import argparse
import json
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile

NAME = re.compile(r"[A-Za-z0-9_.-]+\Z")
PLUSARG = re.compile(r"\+([A-Za-z_][A-Za-z0-9_]*)=([A-Za-z0-9_./,:@%+-]+)\Z")
RESERVED = {"ntb_random_seed", "UVM_TESTNAME", "UVM_VERBOSITY", "UVM_TIMEOUT",
            "TEST_MODE", "VSEQ_MAIN", "wave_type", "gen_wave"}
FIELDS = {"task_id", "tc", "ts", "cfg", "plus_file", "seeds", "plusargs"}


def unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate JSON key: " + key)
        result[key] = value
    return result


def plain_text(value, label):
    if not isinstance(value, str) or not value or any(ord(c) < 32 or ord(c) == 127 for c in value):
        raise ValueError(label + " must be nonempty text without control characters")
    return value


def validate_manifest(source):
    """返回已验证、路径规范化的任务；所有检查完成前不发布文件。"""
    data = json.loads(source.read_text(), object_pairs_hook=unique_object)
    if not isinstance(data, dict) or set(data) != {"schema_version", "tasks"}:
        raise ValueError("root requires exactly schema_version and tasks")
    if type(data["schema_version"]) is not int or data["schema_version"] != 1:
        raise ValueError("unsupported schema_version")
    tasks = data["tasks"]
    if not isinstance(tasks, list) or not 1 <= len(tasks) <= 100000:
        raise ValueError("tasks must contain 1..100000 entries")
    ids, seeds = set(), set()
    for task in tasks:
        if not isinstance(task, dict) or set(task) != FIELDS:
            raise ValueError("task fields must be exactly " + ",".join(sorted(FIELDS)))
        for key in ("task_id", "tc", "ts", "cfg"):
            value = plain_text(task[key], key)
            if not NAME.fullmatch(value) or value in (".", ".."):
                raise ValueError("invalid " + key)
        if task["task_id"] in ids:
            raise ValueError("duplicate task_id")
        ids.add(task["task_id"])
        raw = Path(plain_text(task["plus_file"], "plus_file"))
        task["plus_file"] = plain_text(str((source.parent / raw).resolve(strict=True)), "canonical plus_file")
        if not isinstance(task["seeds"], list) or not task["seeds"]:
            raise ValueError("seeds must be a nonempty array")
        for seed in task["seeds"]:
            if type(seed) is not int or not 1 <= seed <= 2147483646:
                raise ValueError("seed must be an integer in 1..2147483646")
            if seed in seeds:
                raise ValueError("duplicate seed across tasks")
            seeds.add(seed)
            if len(seeds) > 100000:
                raise ValueError("total seeds exceeds 100000")
        if not isinstance(task["plusargs"], list):
            raise ValueError("plusargs must be an array")
        keys = set()
        for token in task["plusargs"]:
            match = PLUSARG.fullmatch(plain_text(token, "plusarg"))
            if not match or match[1] in RESERVED or match[1] in keys:
                raise ValueError("invalid/reserved/duplicate plusarg")
            keys.add(match[1])
    return data


def prepare(source, output):
    """在私有暂存目录完整构建，再发布规范化任务输入。"""
    data = validate_manifest(source)
    output.mkdir(parents=True, exist_ok=True)
    names = ("tasks", "tasks.tsv", "task_manifest.json")
    if any((output / n).exists() or (output / n).is_symlink() for n in names):
        raise ValueError("manifest outputs already exist")
    # 在输出同挂载暂存，避免跨文件系统 rename；只删除自身暂存文件。
    stage = Path(tempfile.mkdtemp(prefix=".task_input.", dir=str(output)))
    published = []
    try:
        (stage / "tasks").mkdir()
        rows = []
        for task in data["tasks"]:
            directory = stage / "tasks" / task["task_id"]
            directory.mkdir()
            (directory / "seeds.txt").write_text("".join(str(s) + "\n" for s in task["seeds"]))
            (directory / "user_plusargs.txt").write_text("".join(a + "\n" for a in task["plusargs"]))
            rows.append("\t".join(task[k] for k in ("task_id", "tc", "ts", "cfg", "plus_file")))
        (stage / "tasks.tsv").write_text("\n".join(rows) + "\n")
        (stage / "task_manifest.json").write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n")
        for name in names:
            os.replace(str(stage / name), str(output / name))
            published.append(name)
    except Exception:
        for name in reversed(published):
            target = output / name
            if target.is_dir():
                shutil.rmtree(str(target))
            else:
                target.unlink()
        raise
    finally:
        shutil.rmtree(str(stage))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--output-dir", required=True, type=Path)
    args = parser.parse_args()
    try:
        prepare(args.input.resolve(strict=True), args.output_dir.resolve())
    except (ValueError, OSError, TypeError) as exc:
        print("invalid task manifest: " + str(exc), file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
