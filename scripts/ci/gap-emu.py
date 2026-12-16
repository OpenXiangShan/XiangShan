#!/usr/bin/env python3
"""Admit a GAP replay on the selected worker before starting the real emu."""

import fcntl
import json
import os
from pathlib import Path
import socket
import sys
import time


GIB = 1024**3
# Guest RAM in the checkpoint maps to a larger host budget including DiffTest.
HOST_GIB = {4: 10, 8: 16}
MAX_PER_NODE = 4
RETRY_SECONDS = 60
ROOT = Path("/nfs/home/share/checkpoints_profiles/gap_pickle_20261214T111044Z")
LOCK_DIR = Path("/tmp") / f"xiangshan-gap-{os.getuid()}"


def memory():
    fields = {}
    for line in Path("/proc/meminfo").read_text().splitlines():
        key, _, value = line.partition(":")
        if key in ("MemTotal", "MemAvailable"):
            number, unit = value.split()
            if unit != "kB":
                raise ValueError("invalid meminfo unit")
            fields[key] = int(number) * 1024
    total, available = fields["MemTotal"], fields["MemAvailable"]
    if not 0 <= available <= total or not total:
        raise ValueError("invalid memory probe")
    return available, max(64 * GIB, total / 10)


def reserve(budget):
    # Local locks cover concurrent CI runs by this account on this worker.
    # Serialize admission and keep one slot locked across exec until emu exits.
    root = LOCK_DIR
    root.mkdir(mode=0o700, exist_ok=True)
    info = root.lstat()
    if root.is_symlink() or info.st_uid != os.getuid() or info.st_mode & 0o077:
        raise RuntimeError(f"Unsafe GAP lock directory: {root}")
    with (root / "admission").open("a") as gate:
        fcntl.flock(gate, fcntl.LOCK_EX)
        free = None
        active = 0
        for index in range(MAX_PER_NODE):
            path = root / f"slot-{index}"
            with path.open("a+") as slot:
                try:
                    fcntl.flock(slot, fcntl.LOCK_EX | fcntl.LOCK_NB)
                except BlockingIOError:
                    slot.seek(0)
                    active += int(slot.read())
                else:
                    free = path
        if free is None:
            return None, "all GAP slots occupied"
        try:
            available, reserve_bytes = memory()
        except (OSError, KeyError, ValueError) as error:
            return None, f"memory probe failed: {error}"
        required = reserve_bytes + (active + budget) * GIB
        detail = (
            f"MemAvailable={available / GIB:.2f} GiB, reserve={reserve_bytes / GIB:.2f} GiB, "
            f"active_budget={active} GiB, host_budget={budget} GiB"
        )
        if available <= required:
            return None, detail
        slot = free.open("w")
        fcntl.flock(slot, fcntl.LOCK_EX)
        slot.write(str(budget))
        slot.flush()
        os.set_inheritable(slot.fileno(), True)
        return slot, detail


def checkpoint(args):
    if args.count("-i") != 1 or args[-1] == "-i" or any(a.split("=", 1)[0] == "--ram-size" for a in args):
        raise SystemExit("Expected one image and no RAM override")
    image = Path(args[args.index("-i") + 1]).resolve(strict=True)
    if not image.is_file() or image.parent.parent.parent != (ROOT / "checkpoint").resolve(strict=True):
        raise SystemExit(f"Unexpected GAP image path: {image}")
    workload, point = image.parents[1].name, image.parent.name
    entry = json.loads((ROOT / "json/checkpoints_all.json").read_text())[workload]
    ram = entry["guest_ram_gib"]
    weight = float(entry["points"][point])
    if type(ram) is not int or ram not in HOST_GIB or image.name != f"_{point}_{weight:.6f}_memory_.zstd":
        raise SystemExit(f"Invalid GAP image or memory: {image}")
    return workload, point, ram


def main():
    args = sys.argv[1:]
    workload, point, ram = checkpoint(args)
    wrapper = Path(__file__).resolve()
    real = wrapper.parent.parent / wrapper.name
    if "--no-diff" in args or "--diff" not in args:
        raise SystemExit("GAP requires DiffTest")
    while True:
        slot, detail = reserve(HOST_GIB[ram])
        print(
            f"{socket.gethostname()} GAP {workload}/{point} guest_ram={ram} GiB, {detail}",
            file=sys.stderr,
            flush=True,
        )
        if slot is not None:
            os.execv(str(real), [str(real), f"--ram-size={ram}GB", *args])
        time.sleep(RETRY_SECONDS)


if __name__ == "__main__":
    main()
