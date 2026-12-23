"""Dispatch GAP replays with perf_trigger's core allocation and SSH cleanup."""

import argparse
from collections import deque
import hashlib
import json
import logging
import os
from pathlib import Path
import random
import select
import shlex
import signal
import subprocess
import time

from gap_check import server_list
from gap_reuse import reuse_checkpoints
from main import RETRY_LIMIT, XiangShan
from modules.gcpt import GCPT
from modules.lock import Heartbeat
from modules.server import MIN_ALLOC_CORES, SSH_STOP_TIMEOUT, Server
from modules.tracker import Tracker
from modules.types import EmuConfig, FreeCoreInfo, PendingTask


RETRY_SECONDS = 60
START_TIMEOUT = 30
CORE_CACHE_SECONDS = 30


def order_by_eta(checkpoints, release, tracker):
    # GAP owns its dispatch queue, so perf_trigger's SPEC ordering never runs.
    path = Path(__file__).parent / "profile" / "data" / f"{release}.json"
    if not path.is_file():
        tracker.warning("No GAP ETA profile for %s, using checkpoint order", release)
        return checkpoints
    profile = json.loads(path.read_text())

    def eta(point):
        return profile.get(point.benchmark, {}).get(point.checkpoint, 0)

    ordered = sorted(checkpoints, key=eta, reverse=True)
    tracker.info(
        "Profile found for %s, sorting checkpoints by ETA (%d/%d pending points matched)",
        release, sum(eta(point) > 0 for point in ordered), len(ordered),
    )
    preview = ", ".join(f"{point} ({eta(point)}s)" for point in ordered[:5])
    tracker.info("GAP first 5 by ETA: %s", preview)
    return ordered


def read_launch_reply(stream):
    deadline = time.monotonic() + START_TIMEOUT
    response = bytearray()
    while len(response) < 4096:
        remaining = max(0, deadline - time.monotonic())
        ready, _, _ = select.select([stream], [], [], remaining)
        if not ready:
            return "ERROR", "startup acknowledgement timed out"
        chunk = os.read(stream.fileno(), 4096)
        if not chunk:
            return "ERROR", "SSH closed before startup acknowledgement"
        response.extend(chunk)
        if b"\n" in response:
            line = response.split(b"\n", 1)[0].decode(errors="replace")
            status, _, detail = line.partition(" ")
            if status in ("STARTED", "WAIT"):
                return status, detail
            break
    return "ERROR", "invalid startup acknowledgement"


class GapServer(Server):
    def __init__(self, hostname, emu_path, tracker, nemu_so_path):
        super().__init__(hostname, emu_path, tracker, nemu_so_path)
        self.reserved_cores = FreeCoreInfo.none()
        self.core_cache_until = 0.0

    def has_current_free_core(self, threads):
        return (
            time.monotonic() < self.core_cache_until
            and self.reserved_cores.free
            and self.reserved_cores.num() >= threads
        )

    def acquire_core(self, threads):
        if not self.has_current_free_core(threads):
            # Request the whole reserved batch and keep its unused CPUs here.
            # Leave time for SSH startup within the 60-second remote reservation.
            self.core_cache_until = time.monotonic() + CORE_CACHE_SECONDS
            self.reserved_cores = self.get_free_cores(max(threads, MIN_ALLOC_CORES))
        return self.reserved_cores.split(threads)

    def launch(self, checkpoint, config, core):
        command = [
            "numactl",
            "-m", str(core.mem_node),
            "-C", f"{core.start}-{core.end}",
            str(self.emu_path),
            "--result-dir", str(checkpoint.result_path),
            "--",
            "-W", str(config.warmup),
            "-I", str(config.max_instr),
            "-i", str(checkpoint.bin_path),
            "-s", str(random.randint(0, 9999)),
            "--diff", str(self.nemu_so_path),
        ]
        if config.cst_file:
            command += ["--cst-file", str(config.cst_file)]
        if config.dump_db:
            command += ["--dump-db", "--db-path", str(checkpoint.db_path)]

        # Defer cancellation until the SSH process is visible to stop_all().
        interrupted = False

        def defer_interrupt(_signum, _frame):
            nonlocal interrupted
            interrupted = True

        previous_handler = signal.signal(signal.SIGINT, defer_interrupt)
        try:
            try:
                proc = self.run(
                    [shlex.quote(arg) for arg in command],
                    stdout=subprocess.PIPE,
                    stderr=None,
                    block=False,
                    stop_on_disconnect=True,
                )
            except OSError as error:
                return "ERROR", str(error)
            task = PendingTask(
                proc=proc,
                name=str(checkpoint),
                free=core,
                command=tuple(command),
                stdout_path=checkpoint.stdout_path,
                stderr_path=checkpoint.stderr_path,
                gcpt=checkpoint,
            )
            self.pending_task.append(task)
        finally:
            signal.signal(signal.SIGINT, previous_handler)
            if interrupted:
                signal.raise_signal(signal.SIGINT)
        with proc.stdout:
            status, detail = read_launch_reply(proc.stdout)
        if status == "STARTED":
            task.started = time.monotonic()
        else:
            proc.stdin.close()
            try:
                proc.wait(timeout=SSH_STOP_TIMEOUT)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait()
            self.pending_task.remove(task)
            self.reserved_cores = FreeCoreInfo.none()
        return status, detail


def retry_or_fail(checkpoint, queue, tracker, detail, *, dispatched=False):
    if checkpoint.retry(RETRY_LIMIT):
        if dispatched:
            tracker.step("assigned", -1)
        tracker.warning("%s will be retried: %s", checkpoint, detail)
        # Match perf_trigger's immediate retries so a long replay cannot fall to the tail.
        queue.appendleft(checkpoint)
    else:
        tracker.error("%s failed after retries: %s", checkpoint, detail)
        tracker.step("completed")
        tracker.step("failed")


def run_checkpoints(checkpoints, servers, config, tracker):
    queue = deque(checkpoints)
    retry_at = {}
    tracker.info(
        "Start running %d checkpoints on %d servers", len(checkpoints), len(servers)
    )
    tracker.debug("Server list: %s", ", ".join(server.hostname for server in servers))
    try:
        while queue or any(server.pending_task for server in servers):
            for server in servers:
                succeeded, failed, _ = server.poll()
                tracker.step("completed", len(succeeded))
                for task in failed:
                    checkpoint = task.gcpt
                    checkpoint.clear_state()
                    if checkpoint.refresh_state() in (GCPT.State.NONE, GCPT.State.RUNNING):
                        retry_or_fail(
                            checkpoint, queue, tracker, f"emulator on {server} exited",
                            dispatched=True,
                        )
                    else:
                        tracker.step("completed")
                        tracker.step("failed")

            if not queue:
                if any(server.pending_task for server in servers):
                    time.sleep(RETRY_SECONDS)
                continue

            checkpoint = queue[0]
            # Use reserved cores before probing new groups.
            candidates = sorted(
                servers,
                key=lambda node: (
                    not node.has_current_free_core(config.threads),
                    len(node.pending_task),
                ),
            )
            for server in candidates:
                if time.monotonic() < retry_at.get(server, 0):
                    continue
                core = server.acquire_core(config.threads)
                if not core.free:
                    tracker.debug("%s cannot allocate a core for %s", server, checkpoint)
                    retry_at[server] = time.monotonic() + RETRY_SECONDS
                    continue
                status, detail = server.launch(checkpoint, config, core)
                if status == "STARTED":
                    queue.popleft()
                    tracker.step("assigned")
                    tracker.info("Started %s on %s (%s)", checkpoint, server, detail)
                    tracker.debug("  on core %d-%d", core.start, core.end)
                    if not queue:
                        tracker.info("Dispatch queue empty, waiting for running checkpoints")
                    break
                retry_at[server] = time.monotonic() + RETRY_SECONDS
                if status == "WAIT":
                    tracker.debug("%s cannot admit %s: %s", server, checkpoint, detail)
                    continue
                queue.popleft()
                retry_or_fail(checkpoint, queue, tracker, f"launch on {server}: {detail}")
                break
            else:
                tracker.info(
                    "Waiting for GAP capacity: %d queued, %d running",
                    len(queue), sum(len(server.pending_task) for server in servers),
                )
                time.sleep(RETRY_SECONDS)
        tracker.info("GAP queue drained. %d checkpoints failed.", tracker.currents["failed"])
    finally:
        Server.stop_all(servers)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gcpt-path", required=True, type=Path)
    parser.add_argument("--json-path", required=True, type=Path)
    parser.add_argument("--result-path", required=True, type=Path)
    parser.add_argument("--emu-path", required=True, type=Path)
    parser.add_argument("--nemu-so-path", required=True, type=Path)
    parser.add_argument("--server-list", required=True)
    parser.add_argument("--benchmarks", default="")
    parser.add_argument("--cst-file", type=Path)
    parser.add_argument("--dump-db", action="store_true")
    parser.add_argument("--log-level", choices=("INFO", "DEBUG"), default="INFO")
    args = parser.parse_args()
    args.gcpt_path = args.gcpt_path.resolve()
    nodes = server_list(args.server_list).split(",")

    console = logging.StreamHandler()
    console.setLevel(args.log_level)
    logfile = args.result_path / time.strftime("runner_%Y-%m-%d_%H-%M-%S.log")
    logging.basicConfig(
        level=logging.DEBUG,
        format="%(asctime)s - %(levelname)5s - %(message)s",
        handlers=[console, logging.FileHandler(logfile)],
    )

    run = XiangShan(args.json_path, args.result_path, args.benchmarks, args.gcpt_path)
    if not run.checkpoints:
        parser.error("no GAP checkpoints match --benchmarks")
    tracker = Tracker(len(run.checkpoints), ["assigned", "completed", "failed"], with_keys=False)
    config = EmuConfig(
        warmup=20_001_024, max_instr=40_001_152, threads=1,
        cst_file=args.cst_file, dump_db=args.dump_db,
    )
    lock_id = hashlib.sha256(os.fsencode(args.gcpt_path)).hexdigest()[:8]
    # Serialize matching GAP runs across attempts, independently of SPEC jobs.
    build = args.result_path.parent
    lock = Heartbeat(f"gap_trigger_{lock_id}", build, RETRY_SECONDS)
    while not lock.try_acquire():
        tracker.info("Waiting for the result directory lock")
        time.sleep(RETRY_SECONDS)
    try:
        pending = run.checkpoints
        if config.dump_db:
            tracker.info("GAP database requested, running all selected checkpoints afresh")
        else:
            pending = reuse_checkpoints(
                run.checkpoints, args.result_path, args.json_path,
                build / args.emu_path.name, args.nemu_so_path, args.cst_file,
            )
        reused = len(run.checkpoints) - len(pending)
        tracker.step("assigned", reused)
        tracker.step("completed", reused)
        tracker.info("Reused %d/%d GAP checkpoints, %d to run", reused, len(run.checkpoints), len(pending))
        if pending:
            pending = order_by_eta(pending, run.ckpt_version, tracker)
            servers = [
                GapServer(node, args.emu_path, tracker, args.nemu_so_path)
                for node in nodes
            ]
            run_checkpoints(pending, servers, config, tracker)
    finally:
        lock.release()


if __name__ == "__main__":
    main()
