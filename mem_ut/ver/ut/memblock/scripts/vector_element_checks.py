#!/usr/bin/env python3
"""在真实事件及日志的内存副本校准。传入解包后的冻结目录。"""
import sys
import unittest
from io import StringIO
from pathlib import Path

from vector_element_feedback import ElementTrace, fof_result, order_of, split_piece, forwarded_pa, unordered_explain


def read(seed):
    events = root / "evidence" / "verify01" / f"common_{seed}.events"
    log = root / "verify01" / "status" / f"seed_{seed}.final.log"
    return events.read_text().splitlines(), log.read_text()


def run(lines, log):
    return ElementTrace().parse(StringIO("\n".join(lines)+"\n")).finish(log)


def find_event(lines, event, nth=0):
    return [i for i, line in enumerate(lines) if line.split()[5:6] == [event]][nth]


def mutate(lines, i, column, value):
    row = lines[i].split()
    row[column] = str(value)
    lines[i] = " ".join(row)


def number(lines):
    for i in range(1, len(lines)-1):
        mutate(lines, i, 0, i)
    mutate(lines, -1, 1, len(lines)-2)


class Calibration(unittest.TestCase):
    def test_identity_chain_ok(self):
        reports = run(*read(16221202))
        self.assertEqual([(x["writer"],x["reader"]) for x in reports["chain"]], [("73","79"),("88","90")])

    def test_identity_disjoint(self):
        lines, log = read(16221202)
        second = next(r for r in log.splitlines() if "[RM_DUAL_CHAIN] dir=V2S" in r)
        with self.assertRaises(ValueError):
            run(lines, log.replace(second,second.replace("pa=000082dc3640","pa=000082dc3641")))

    def test_identity_late(self):
        lines, log = read(16221202)
        t = ElementTrace().parse(iter(lines))
        stale = next(k for k in t.canceled if t.ids[k][1] in (10,11) and k[0] in t.finished)
        self.assertNotIn(stale,t.groups)
        self.assertNotEqual(stale,t.finished[stale[0]][0])
        idx = next(i for i,l in enumerate(lines) if " VX "+str(stale[0])+" " in l)
        mutate(lines,idx,7,stale[1])
        with self.assertRaises(ValueError):
            run(lines,log)

    def test_identity_duplicate(self):
        lines, log = read(16221301)
        i = find_event(lines,"VPORT")
        lines.insert(i,lines[i])
        number(lines)
        with self.assertRaisesRegex(ValueError,"duplicate VPORT"):
            run(lines,log)

    def test_pa_split_ok(self):
        lines, log = read(16221201)
        i = find_event(lines,"VB",1)
        lines.insert(i,lines[i])
        mutate(lines,i,6,int(lines[i].split()[6])-1)
        mutate(lines,i,-1,"16ff")
        number(lines)
        c = run(lines,log)["counts"]
        self.assertEqual((c["split_retry"],c["split_equal"],c["load_missing"]),(1,4,0))

    def test_pa_wrong_page(self):
        lines, log = read(16221201)
        i = find_event(lines,"VB",1)
        mutate(lines,i,10,"8f603000")
        r = run(lines,log)
        self.assertEqual((r["result"],r["counts"]["wrong_pa"]),("FAIL",3))
        self.assertEqual(r["problems"]["(115, 0)"]["wrong_pa"][:2],[3,1])

    def test_pa_missing(self):
        lines, log = read(16221201)
        del lines[find_event(lines,"VB",1)]
        number(lines)
        r = run(lines,log)
        self.assertEqual((r["result"],r["counts"]["load_missing"]),("INCOMPLETE",3))

    def test_pa_forward_without_proof(self):
        lines, log = read(16221301)
        del lines[find_event(lines,"VL")]
        number(lines)
        self.assertEqual(run(lines,log)["counts"]["load_missing"],4)

    def test_pa_overfetch(self):
        self.assertEqual(split_piece(0xafff,4,True),(0xb000,15))
        self.assertEqual(run(*read(16221201))["counts"]["split_overfetch"],1)

    def test_order_retry_ok(self):
        c = run(*read(16221301))["counts"]
        self.assertEqual(c["load_local_INCREASING"],15)
        self.assertGreater(c["load_replay_return"],0)

    def test_order_inverted(self):
        lines, log = read(16221301)
        i,j = [find_event(lines,"VL",n) for n in range(2)]
        a,b = [lines[k].split()[6] for k in (i,j)]
        mutate(lines,i,6,b)
        mutate(lines,j,6,a)
        r = run(lines,log)
        self.assertEqual((r["result"],r["counts"]["order_inversion"]),("FAIL",1))
        self.assertEqual(r["counts"]["load_equal"],r["counts"]["load_required"])

    def test_order_unknown(self):
        self.assertEqual(order_of({0:{4},1:{4}}),"SAME_CYCLE")
        self.assertEqual(run(*read(16221301))["counts"]["store_local_SAME_CYCLE"],7)

    def test_fof_first_late(self):
        lines, log = read(16221308)
        trace = ElementTrace().parse(iter(lines))
        key = next(k for k,(h,_,_) in trace.inputs.items() if h[8] and h[9] == 0)
        t,d,e,v,a = trace.fault_returns[key][0]
        trace.fault_returns[key].insert(0,(t-1,d+1,e+4,4,a+16))
        self.assertEqual(trace.finish(log)["counts"]["fof_zero_late_candidate"],1)

    def test_fof_range(self):
        self.assertEqual(fof_result(5,8,3,0,1,1,5),"interval_only")
        with self.assertRaises(ValueError):
            fof_result(5,8,6,0,1,1,5)

    def test_fof_mask(self):
        r = run(*read(16221308))
        self.assertEqual((r["counts"]["fof_masked_zero_later"],r["counts"]["fof_equal"]),(8,8))

    def test_mask_protected(self):
        lines, log = read(16221201)
        i = find_event(lines,"VS")
        mutate(lines,i,10,"ffc1")
        self.assertEqual(run(lines,log)["counts"]["extra_write"],1)

    def test_std_replay(self):
        lines, log = read(16221301)
        i = find_event(lines,"VSTD")
        lines.insert(i,lines[i])
        number(lines)
        self.assertEqual(run(lines,log)["counts"]["duplicate_std"],1)

    def test_vstart_prefix(self):
        lines, log = read(16221303)
        i = find_event(lines,"VS")
        mutate(lines,i,10,"ff01")
        self.assertGreater(run(lines,log)["counts"]["extra_write"],0)

    def test_mask_store_end(self):
        lines, log = read(16221302)
        idx = next(i for i,l in enumerate(lines) if " VX " in l and l.split()[9:13] == ["1","3","0","9"])
        i = next(j for j in range(idx,len(lines)) if " VS " in lines[j])
        self.assertEqual(int(lines[i].split()[10],16),3)
        mutate(lines,i,10,"7")
        self.assertEqual(run(lines,log)["counts"]["extra_write"],1)

    def test_audit_empty(self):
        for seed in (16221304,16221305):
            self.assertEqual(run(*read(seed))["result"],"NO_SAMPLE")

    def test_audit_loss(self):
        lines, log = read(16221201)
        mutate(lines,find_event(lines,"VB"),10,"8f603fff")
        del lines[find_event(lines,"VB",1)]
        number(lines)
        r = run(lines,log)
        self.assertEqual((r["result"],r["counts"]["load_missing"],r["counts"]["wrong_pa"]),("FAIL",3,1))
        self.assertEqual(r["counts"]["macros"],92)

    def test_port_vstart(self):
        lines, log = read(16221303)
        mutate(lines,find_event(lines,"VPORT"),10,0)
        with self.assertRaisesRegex(ValueError,"port payload"):
            run(lines,log)

    def test_fof_tail_without_ready(self):
        lines, log = read(16221309)
        self.assertEqual(run(lines,log)["result"],"CHECKED")
        ports = [i for i,line in enumerate(lines) if " VPORT " in line and
                 int(line.split()[2]) in (2814,5244,9766) and line.split()[6] == "0"]
        self.assertEqual(len(ports),3)
        for i in reversed(ports):
            del lines[i]
        number(lines)
        with self.assertRaisesRegex(ValueError,"port/fire"):
            run(lines,log)

    def test_store_fifo_inverted(self):
        lines, log = read(16221301)
        i, j = [find_event(lines,"VS",n) for n in range(2)]
        self.assertEqual(lines[i].split()[6],lines[j].split()[6])
        mutate(lines,i,7,1)
        mutate(lines,j,7,0)
        r = run(lines,log)
        self.assertEqual(r["counts"]["fifo_inversion"],1)
        self.assertEqual(r["counts"]["store_equal"],r["counts"]["store_required"])

    def test_std_missing(self):
        lines, log = read(16221301)
        del lines[find_event(lines,"VSTD")]
        number(lines)
        r = run(lines,log)
        self.assertEqual((r["result"],r["counts"]["missing_std"]),("INCOMPLETE",1))

    def test_order_unordered(self):
        writes = [{0:10,1:11},{0:20,1:21},{1:30,2:31}]
        self.assertTrue(unordered_explain(writes,{0:20,1:30,2:31}))
        self.assertFalse(unordered_explain(writes,{0:10,1:21,2:31}))

    def test_pa_forward(self):
        owner = (77,1,4,0,2)
        t = (owner,0x2001,0xa001)
        f = (owner,0x2001,(73,0),0xa001,True)
        self.assertEqual(forwarded_pa(owner,t,f),0xa001)
        self.assertIsNone(forwarded_pa(owner,t,None))
        self.assertIsNone(forwarded_pa((77,2,4,0,2),t,f))
        with self.assertRaisesRegex(ValueError,"forward PA"):
            forwarded_pa(owner,t,(*f[:3],0xb001,True))

    def test_mapping_disagreement(self):
        lines, log = read(16221301)
        i = next(i for i,l in enumerate(lines) if " MAP 87345 87345 " in l)
        mutate(lines,i,7,"87347")
        with self.assertRaisesRegex(ValueError,"mapping disagreement"):
            run(lines,log)

    def test_split_mapping_disagreement(self):
        lines, log = read(16221201)
        i = next(i for i,l in enumerate(lines) if " MAP 8a757 8f605 " in l)
        mutate(lines,i,7,"8f603")
        with self.assertRaisesRegex(ValueError,"split PPN mismatch"):
            run(lines,log)

    def test_footer(self):
        lines, log = read(16221303)
        with self.assertRaises(ValueError):
            run(lines[:-1],log)


if __name__ == "__main__":
    root = Path(sys.argv.pop(1))
    unittest.main(verbosity=2)
