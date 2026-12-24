#!/usr/bin/env python3
"""用冻结校准日志的内存副本测试错误路径。"""
import argparse
from io import StringIO
from pathlib import Path
from unittest import TestCase, main

from common_feedback import Trace


def parse(text):
    return Trace().parse(StringIO(text))


def change(data, selector, column, value, occurrence=0):
    lines = data.splitlines()
    i = [i for i, row in enumerate(lines) if selector in row][occurrence]
    row = lines[i].split()
    row[column] = str(value)
    lines[i] = " ".join(row)
    return "\n".join(lines) + "\n"


class CommonChecks(TestCase):
    def test_geometry(self):
        for n in (8, 16, 65536):
            mapping = [(3*i) % n for i in range(n)]
            self.assertEqual(len(set(mapping)), n)
            self.assertTrue(all(abs(x-y) > 1 for x, y in zip(mapping, mapping[1:] + [0])))

    def test_positive(self):
        seg = parse(segment)
        self.assertTrue(seg.count["WAIT"] and seg.count["REWIND"] and seg.count["retry"])
        self.assertTrue(seg.opportunities["A4"])
        self.assertEqual(seg.anchors[0], seg.anchors[320])
        self.assertTrue(seg.audit_rm(log))
        self.assertTrue(all(row[-1] == 3 for row in parse(page).pairs))
        self.assertGreater(len(parse(page).pairs), 0)

    def test_missing_evidence(self):
        for data in (segment.rsplit("END", 1)[0], segment.replace("END ", "TRUNCATED "),
                     change(segment, " TABLE ", 0, 123), change(segment, " COMMIT ", 4, 2)):
            with self.subTest():
                with self.assertRaises(ValueError):
                    parse(data)

    def test_wrong_identity(self):
        for selector, column, value in [
            (" ACTIVE 1 1 ", 7, 0), (" COMMIT 1 1 ", 7, 0),
            (" COMMIT ", 9, 131), (" ISSUE ", 7, 99), (" VISSUE ", 7, 99),
            (" VISSUE ", -1, 1), (" ALLOC S ", 10, 56), (" ALLOC L ", 10, 72),
            (" FREE S ", 7, 1), (" REWIND L ", 8, 44), (" E 09d ", -1, "02"),
            (" DFIRE ", 6, 0), (" WAIT ", 7, 1), (" WAIT ", 9, 9)]:
            with self.subTest(selector=selector, column=column):
                with self.assertRaises((KeyError, ValueError)):
                    parse(change(segment, selector, column, value))

    def test_duplicate_attempt(self):
        parts = segment.splitlines()
        i = next(i for i, row in enumerate(parts) if " ISSUE " in row)
        parts[i+1] = " ".join(parts[i+1].split()[:5] + parts[i].split()[5:])
        with self.assertRaisesRegex(ValueError, "duplicate attempt"):
            parse("\n".join(parts))

    def test_wrong_page(self):
        with self.assertRaisesRegex(ValueError, "split PPN"):
            parse(change(page, " B 00c 0e 0 ", 11, "00008b59ffff"))

    def test_log_mismatch(self):
        for bad in (log.replace("+ntb_random_seed=16221202", "+ntb_random_seed=12"),
                    log.replace("w_epoch=1 w_rob=146", "w_epoch=0 w_rob=146"),
                    log.replace("expected=40 actual=40", "expected=40 actual=41")):
            self.assertNotEqual(log, bad)
            with self.assertRaises(ValueError):
                parse(segment).audit_rm(bad)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("evidence", type=Path)
    args = parser.parse_args()
    segment = (args.evidence/"common_16221202.events").read_text()
    page = (args.evidence/"common_16221201.events").read_text()
    log = (args.evidence/"seed_16221202.final.log").read_text()
    main(argv=["common_feedback_checks"], verbosity=2)
