"""Regression tests for the counters and weighting used by the GAP report."""

import io
import json
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

import gap_check


class GapReportTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.score = self.root / "report.txt"
        self.score.write_text("Checkpoints     : 2/2\n")
        self.plan = {
            "graph_a_1_0.750000": ("graph_a", 0.75, 100000000),
            "graph_a_2_0.250000": ("graph_a", 0.25, 100000000),
        }
        self.first = self.replay("graph_a_1_0.750000", "core.backend.rob", 10000064)
        self.second = self.replay("graph_a_2_0.250000", "xiangshan.backend.rob.RobImp@2f72bbb1", 30000192)

    def replay(self, name, rob, measured_cycles):
        path = self.root / name
        path.mkdir()
        (path / "simulator_out.txt").write_text(
            "Difftest enabled.\nWarmup finished.\nEXCEEDING CYCLE/INSTR LIMIT\n"
            "Core-0 instrCnt = 40,001,152, cycleCnt = 0\n"
        )
        with (path / "simulator_err.txt").open("w") as log:
            for cycles, insts in [(5000000, 20001024), (measured_cycles, 20000128)]:
                if rob.endswith(".rob"):
                    print(f"SimTop.core.frontend.inner: numCycles, {cycles}", file=log)
                print(f"{rob}: clock_cycle, {cycles}", file=log)
                print(f"{rob}: commitInstr, {insts}", file=log)
        return path

    def test_weighted_measurement(self):
        with redirect_stdout(io.StringIO()) as out:
            gap_check.check_report(self.score, self.plan)
        self.assertIn("graph_a 2 1.0000000 0.750000 1.333333", out.getvalue())
        metrics = json.loads((self.root / "metrics_summary.json").read_text())
        self.assertEqual(metrics["graph_a"]["ipc"], 4 / 3)
        self.assertEqual(metrics["graph_a"]["roi_insts"], 100000000)

    def test_invalid_counters(self):
        for path, old, new, error in [
            (self.second, "commitInstr, 20000128", "", "expected two ROB phases"),
            (self.first, "numCycles, 5000000", "numCycles, 1", "cycles disagree"),
            (self.first, "commitInstr, 20000128", "commitInstr, 100", "invalid GAP replay"),
            (self.second, "clock_cycle, 5000000", "clock_cycle, 0", "expected two ROB phases"),
        ]:
            with self.subTest(old=old):
                log = path / "simulator_err.txt"
                original = log.read_text()
                log.write_text(original.replace(old, new))
                with self.assertRaisesRegex(ValueError, error):
                    gap_check.check_replay(path)
                log.write_text(original)
        with (self.first / "simulator_err.txt").open("a") as log:
            print("core.backend.rob: commitInstr, 10", file=log)
        with self.assertRaisesRegex(ValueError, "expected two ROB phases"):
            gap_check.check_replay(self.first)

    def test_incomplete_report(self):
        self.score.write_text("Checkpoints     : 1/2\n")
        with self.assertRaisesRegex(ValueError, "Expected 2/2"):
            gap_check.check_report(self.score, self.plan)
        self.assertFalse((self.root / "metrics_summary.json").exists())


if __name__ == "__main__":
    unittest.main()
