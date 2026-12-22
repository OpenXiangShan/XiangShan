"""Check recovery from interrupted runs without starting any emulators."""

import os
import tempfile
import unittest
from pathlib import Path

from gap_reuse import reuse_checkpoints


class Checkpoint:
    benchmark = "graph_a"

    def __init__(self, result, point):
        self.result_path = result / f"{self.benchmark}_{point}_0.500000"
        self.bin_path = result.parent / f"_{point}_0.500000_memory_.zstd"
        self.bin_path.touch()

    def __str__(self):
        return self.result_path.name


class GapReuseTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.result = self.root / "gap-12-1"
        self.result.mkdir()
        self.profile = self.root / "profile.json"
        self.profile.write_text('{"graph_a": {"guest_ram_gib": 4}}')
        self.emu = self.root / "emu-gsim"
        self.ref = self.root / "nemu.so"
        self.emu.touch()
        self.ref.touch()
        self.cst = self.root / "config.txt"
        self.cst.write_text("pf_enable0 1\n")
        self.a = Checkpoint(self.result, 1)
        self.b = Checkpoint(self.result, 2)
        self.old = self.replay("gap-9-1", self.a)

    def replay(self, run, point):
        directory = self.root / run / str(point)
        directory.mkdir(parents=True)
        (directory.parent / self.emu.name).touch()
        (directory / "simulator_out.txt").write_text(
            f"[INFO] file for constantin: loaded from {self.cst}.\n"
            "[INFO] constant updated: pf_enable0 = 1\n"
            f"The image is {point.bin_path}\nThe reference model is {self.ref}\n"
            "Using simulated 4096MB RAM\nDifftest enabled.\nWarmup finished.\n"
            "EXCEEDING CYCLE/INSTR LIMIT\nCore-0 instrCnt = 40,001,152, cycleCnt = 100\n"
        )
        (directory / "simulator_err.txt").write_text(
            "core.rob: clock_cycle, 50\ncore.rob: commitInstr, 20001024\n"
            "core.rob: clock_cycle, 50\ncore.rob: commitInstr, 20000128\n"
        )
        return directory

    def recover(self, *points):
        return reuse_checkpoints(points, self.result, self.profile, self.emu, self.ref, self.cst)

    def test_merge_attempts_and_preserve_source(self):
        newer = self.replay("gap-11-1", self.a)
        (newer / "simulator_err.txt").write_text("truncated\n")
        self.replay("gap-11-1", self.b)
        (self.old / "score.txt").touch()
        with self.assertLogs(level="WARNING"):
            self.assertEqual(self.recover(self.a, self.b), [])
        self.assertEqual(set(self.result.iterdir()), {self.a.result_path, self.b.result_path})
        self.assertFalse((self.a.result_path / "score.txt").exists())
        for filename in ("simulator_out.txt", "simulator_err.txt"):
            log = self.a.result_path / filename
            original = self.old / filename
            self.assertEqual(log.read_bytes(), original.read_bytes())
            self.assertFalse(log.samefile(original))

    def test_selected_points_only_and_latest_attempt_first(self):
        self.replay("gap-9-2", self.a)
        latest = self.replay("gap-9-10", self.a)
        with (latest / "simulator_out.txt").open("a") as log:
            print("latest", file=log)
        self.replay("gap-11-1", self.b)
        self.assertEqual(self.recover(self.a), [])
        self.assertFalse(self.b.result_path.exists())
        self.assertIn("latest", (self.a.result_path / "simulator_out.txt").read_text())

    def test_missing_and_unfinished(self):
        (self.old / "simulator_out.txt").write_text("Warmup finished.\n")
        self.assertEqual(self.recover(self.a, self.b), [self.a, self.b])
        self.assertEqual(list(self.result.iterdir()), [])

    def test_reject_incompatible_and_invalid_logs(self):
        for filename, old, new in (
            ("out", "4096MB RAM", "8192MB RAM"),
            ("out", str(self.a.bin_path), str(self.b.bin_path)),
            ("out", str(self.ref), "/wrong/ref"),
            ("out", "Difftest enabled.", "BAD TRAP"),
            ("out", "Warmup finished.", "Warmup finished.\nGOOD TRAP"),
            ("err", "20000128", "20000193"),
        ):
            with self.subTest(old=old):
                log = self.old / f"simulator_{filename}.txt"
                original = log.read_text()
                log.write_text(original.replace(old, new))
                with self.assertLogs(level="WARNING"):
                    self.assertEqual(self.recover(self.a), [self.a])
                log.write_text(original)
        self.assertFalse(self.a.result_path.exists())

    def test_same_constantin_filename_different_settings(self):
        self.cst.write_text("pf_enable0 0\n")
        with self.assertLogs(level="WARNING"):
            self.assertEqual(self.recover(self.a), [self.a])
        self.cst = None
        with self.assertLogs(level="WARNING"):
            self.assertEqual(self.recover(self.a), [self.a])
        out = self.old / "simulator_out.txt"
        out.write_text(out.read_text().split("\n", 2)[-1])
        self.assertEqual(self.recover(self.a), [])

    def test_skip_database_and_rebuilt_emulator(self):
        db = self.old / "simulator.db"
        db.touch()
        self.assertEqual(self.recover(self.a), [self.a])
        db.unlink()
        # Simulate a wrapper installed before the current build was staged.
        os.utime(self.old.parent / self.emu.name, (1, 1))
        self.assertEqual(self.recover(self.a), [self.a])

    def test_incomplete_and_linked_logs_are_not_imported(self):
        log = self.old / "simulator_err.txt"
        moved = log.rename(self.root / "other.txt")
        self.assertEqual(self.recover(self.a), [self.a])
        log.symlink_to(moved)
        self.assertEqual(self.recover(self.a), [self.a])
        self.assertFalse(self.a.result_path.exists())
