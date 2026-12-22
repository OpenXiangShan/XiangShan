"""Recover validated GAP logs from earlier attempts of the same RTL build."""

from collections import Counter
import json
import logging
from pathlib import Path
import re
import tempfile

from gap_check import replay_cpi


def previous_runs(result, profile, emulator, reference):
    # perf-build stages these files before perf-run installs the per-run wrapper.
    # Old runs have no manifest. Never import across a rebuild or a new release.
    inputs_changed = max(p.stat().st_ctime_ns for p in (profile, emulator, reference))
    runs = []
    for path in result.parent.glob("gap-*-*"):
        match = re.fullmatch(r"gap-(\d+)-(\d+)", path.name)
        if not match or path == result or path.is_symlink() or not path.is_dir():
            continue
        wrapper = path / emulator.name
        if wrapper.is_symlink() or not wrapper.is_file():
            continue
        staged = wrapper.stat().st_mtime_ns
        if staged >= inputs_changed:
            runs.append((tuple(map(int, match.groups())), path, staged))
    return sorted(runs, reverse=True)


def read_candidate(source, image, ram, reference, constants):
    stdout = source / "simulator_out.txt"
    stderr = source / "simulator_err.txt"
    if source.is_symlink() or (source / "simulator.db").exists():
        return None
    if any(p.is_symlink() or not p.is_file() for p in (stdout, stderr)):
        return None
    out = stdout.read_bytes()
    text = out.decode(errors="replace")
    # Reject incomplete logs before reading the much larger performance dump.
    if "EXCEEDING CYCLE/INSTR LIMIT" not in text:
        return None
    if "Error:" in text or "SOME SIGNAL STOPS THE PROGRAM" in text:
        return None
    if re.findall(r"^The image is (.+)$", text, re.M) != [str(image)]:
        raise ValueError("checkpoint image differs")
    if re.findall(r"^The reference model is (.+)$", text, re.M) != [str(reference)]:
        raise ValueError("reference model differs")
    if re.findall(r"^Using simulated (\d+)MB RAM$", text, re.M) != [str(ram * 1024)]:
        raise ValueError("guest RAM differs")

    # The shared Constantin filename can stay the same when its contents change.
    loaded = "[INFO] file for constantin: loaded from " in text
    updates = re.findall(r"^\[INFO\] constant updated: (\S+) = (\d+)$", text, re.M)
    if loaded != (constants is not None) or updates != (constants or []):
        raise ValueError("Constantin settings differ")

    err = stderr.read_bytes()
    replay_cpi(source.name, text, err.decode(errors="replace"))
    return out, err


def publish_logs(destination, out, err):
    # Publish exactly the verified bytes. A cancellation must not leave a
    # half-written point visible to another run or change the original logs.
    with tempfile.TemporaryDirectory(dir=destination.parent, prefix=".reuse-") as tmp:
        point = Path(tmp) / destination.name
        point.mkdir()
        (point / "simulator_out.txt").write_bytes(out)
        (point / "simulator_err.txt").write_bytes(err)
        point.rename(destination)


def reuse_checkpoints(checkpoints, result, profile, emulator, reference, cst_file):
    runs = previous_runs(result, profile, emulator, reference)
    catalog = json.loads(profile.read_text())
    constants = None
    if cst_file:
        fields = iter(cst_file.read_text().split())
        constants = list(zip(fields, fields, strict=True))
    reused = Counter()
    pending = []
    for checkpoint in checkpoints:
        image = checkpoint.bin_path
        ram = catalog[checkpoint.benchmark]["guest_ram_gib"]
        for _, run, staged in runs:
            source = run / str(checkpoint)
            if not source.is_dir() or image.stat().st_ctime_ns > staged:
                continue
            try:
                logs = read_candidate(source, image, ram, reference, constants)
            except (OSError, ValueError) as error:
                logging.warning("Skipping %s: %s", source, error)
                continue
            if logs is not None:
                publish_logs(checkpoint.result_path, *logs)
                logging.debug("Reused %s from %s", checkpoint, run.name)
                reused[run.name] += 1
                break
        else:
            pending.append(checkpoint)
    for name, count in reused.items():
        logging.info("Reused %d GAP checkpoints from %s", count, name)
    return pending
