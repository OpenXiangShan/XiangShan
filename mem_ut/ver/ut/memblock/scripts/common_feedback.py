#!/usr/bin/env python3
"""公共事件 v1 的离线核对。记录按运行独立处理，缺证时取消整场覆盖资格。"""
import argparse
import hashlib
import json
import re
from collections import Counter, defaultdict
from pathlib import Path

from summarize_dual_rm import analyze


def require(ok, msg):
    if not ok:
        raise ValueError(msg)


def hexval(x):
    return int(x, 16)


class Ledger:
    """按物理槽和分配代记账。释放和撤销分别使用头指针与尾指针。"""

    def __init__(self, sizes):
        self.sizes = sizes
        self.owners = {}
        self.gens = Counter()
        self.by_owner = Counter()
        self.history = []
        self.tail = {}
        self.head = {}

    def apply(self, event, q, flag, pos, count, serial, owner=None):
        size = self.sizes[q]
        require(flag in (0, 1) and 0 <= pos < size and 0 < count <= size, "queue bounds")
        start = flag * size + pos
        cursor = self.head if event == "FREE" else self.tail
        require(cursor.get(q, start) == start, "queue pointer discontinuity")
        step = -1 if event == "REWIND" else 1
        for off in range(count):
            at = (start + (off if step == 1 else -1-off)) % (size * 2)
            slot = q, at % size
            if event == "ALLOC":
                require(slot not in self.owners, "live physical slot reuse")
                self.gens[slot] += 1
                self.owners[slot] = at, owner, self.gens[slot], serial
                self.by_owner[owner[:2]] += 1
            else:
                require(slot in self.owners, "release without owner")
                ptr, old, gen, alloc = self.owners.pop(slot)
                require(ptr == at, "release flag mismatch")
                self.by_owner[old[:2]] -= 1
                self.history.append([q, at % size, at // size, gen, *old, alloc, serial, event])
        cursor[q] = (start + step * count) % (size * 2)


class Trace:
    def __init__(self):
        self.count = Counter()
        self.opportunities = defaultdict(set)
        self.active = {}
        self.ids = {}
        self.epochs = {}
        self.finished = {}
        self.canceled = set()
        self.issued = set()
        self.attempts = set()
        self.enq = {}
        self.accepted = set()
        self.anchors = {}
        self.tags = {}
        self.mapping = {}
        self.pairs = []
        self.terminal_time = {}
        self.release_time = {}
        self.last_fault = {}
        self.reuse = []
        self.pending_vec_loads = set()
        self.addr_head = None
        self.raw = {}
        self.raw_candidates = []
        self.start = None
        self.smb = None
        self.timer = None
        self.response = None
        self.redirect = None
        self.exception = None
        self.domain = None
        self.size = 0
        self.seq = self.time = self.tick = 0

    def parse(self, lines):
        head = next(lines).split()
        require(len(head) == 6 and head[:2] == ["V", "1"], "schema")
        self.seed, self.rob, lq, sq = map(int, head[2:])
        self.slots = Ledger({"L": lq, "S": sq})
        for line in lines:
            words = line.split()
            require(words and words[0] != "TRUNCATED", "truncated")
            if words[0] == "END":
                require(len(words) == 3 and int(words[1]) == self.seq and int(words[2]) >= self.tick
                        and next(lines, None) is None, "bad footer")
                break
            seq, time, sample, reset, table = map(int, words[:5])
            require(seq == self.seq + 1 and time >= self.time and seq <= 2000000, "sequence/time")
            self.seq, self.time, self.sample = seq, time, sample
            event, args = words[5], words[6:]
            self.count[event] += 1
            if event == "TABLE":
                require(not self.domain and table > 0, "split multi-table run before accounting")
                self.domain = reset, table
                self.size = int(args[0])
                continue
            if self.domain is None:
                require(event == "HW" and args[1] in ("P", "X", "M"), "pre-table event")
                continue
            require(self.domain == (reset, table), "domain change")
            self.event(event, args)
        else:
            raise ValueError("no END")
        require(self.size and len(self.finished) == self.size and not self.active, "incomplete UID lifecycle")
        require(not self.slots.owners and not self.enq, "unsettled queues")
        require(self.response is None and self.timer is None, "unsettled service")
        for uid, anchor in self.anchors.items():
            key = self.finished[uid][0]
            require(self.ids[key] == anchor and key in self.accepted and key in self.issued, "anchor mismatch")
        return self

    def event(self, ev, a):
        # 向量扩展的完整性与逐元素结论由 vector_element_feedback 独立核对。
        if ev in ("VX","VI","VD","VR","VW","VB","VL","VS","VEND","VPORT","VSTD","VFAULT"):
            return
        if ev == "HW":
            self.hardware(int(a[0]), a[1], a[2:])
        elif ev == "ANCHOR":
            self.anchors[int(a[0])] = self.identity(a[1:])
        elif ev == "MAP":
            if a[2:] == ["0", "0"]:
                self.mapping[hexval(a[0])] = hexval(a[1])
        elif ev in ("WAIT", "SELECT", "DFIRE"):
            self.service(ev, list(map(int, a)))
        elif ev in ("FREE", "REWIND"):
            previous = len(self.slots.history)
            self.slots.apply(ev, a[0], *map(int, a[1:]), self.seq)
            for row in self.slots.history[previous:]:
                old = tuple(row[4:6])
                if not self.slots.by_owner[old]:
                    self.release_time[old] = self.sample
                    self.pending_vec_loads.discard(old)
        elif ev == "ALLOC":
            q = a[0]
            uid, epoch, idx, flag, pos, num, target = map(int, a[1:])
            key = uid, epoch
            require(self.active.get(uid) == key, "allocation without owner")
            rob = self.ids[key][0]
            req = rob, idx, q
            require(req not in self.enq, "ambiguous launch")
            self.enq[req] = key, num, (flag << 6) | pos, target, self.sample
            self.slots.apply(ev, q, flag, pos, num, self.seq, (uid, epoch, idx))
        else:
            self.macro(ev, a)

    def identity(self, a):
        flag, value, op = map(int, a[:3])
        require(flag in (0, 1) and 0 <= value < self.rob, "ROB range")
        return (flag << 8) | value, op, hexval(a[3])

    def macro(self, ev, a):
        uid, epoch = key = tuple(map(int, a[:2]))
        require(0 <= uid < self.size, "UID range")
        if ev == "ACTIVE":
            require(uid not in self.active and uid not in self.finished and
                    epoch > self.epochs.get(uid, -1), "duplicate/stale activation")
            self.epochs[uid] = epoch
            self.active[uid] = key
            self.ids[key] = self.identity(a[2:])
            rob, op, _ = self.ids[key]
            if self.start is None:
                self.start = self.ordinal(rob)
            require(self.ordinal(rob) == (self.start + uid) % (2*self.rob), "ROB progression")
            if rob in self.last_fault and op in (3, 11):
                fault = self.last_fault[rob]
                if fault[0] < uid:
                    self.reuse.append([*fault, *key, rob, self.terminal_time[fault],
                                       self.release_time.get(fault), self.sample, self.exception == rob])
            if rob in self.tags and self.tags[rob][0] != uid:
                old = self.tags[rob]
                self.count["full_tag_reuse"] += 1
                if self.slots.by_owner[old] and self.ids[old][1] == 11 and self.exception == rob:
                    self.count["exception_reuse_candidate"] += 1
            self.tags[rob] = key
            return
        require(self.active.get(uid) == key, "late or unknown epoch")
        rob, op, _ = self.ids[key]
        if ev in ("ISSUE", "VISSUE"):
            attempt = (key, ev, *map(int, a[2:5]))
            require(attempt not in self.attempts, "duplicate attempt")
            if ev == "VISSUE":
                require(int(a[7]) == 0, "unapplied vector fire")
            self.attempts.add(attempt)
            self.issued.add(key)
            self.count["retry"] += int(a[4]) > 0
            return
        require(ev in ("CANCEL", "COMMIT") and rob == (int(a[2]) << 8 | int(a[3])), "terminal tag")
        if ev == "COMMIT":
            require(uid == len(self.finished), "commit order")
            self.terminal_time[key] = self.sample
            if op == 11 and int(a[4]) == 1:
                self.last_fault[rob] = key
            if op == 10 and self.slots.by_owner[key]:
                self.pending_vec_loads.add(key)
            self.finished[uid] = key, int(a[4])
            self.count["fault"] += int(a[4]) == 1
        else:
            require(int(a[4]) == 1, "cancel inactive")
            self.canceled.add(key)
            if (op == 10 and key in self.accepted and key in self.issued and
                    self.redirect and self.sample == self.redirect[0] + 1 and
                    self.slots.by_owner[key] > 0):
                _, target, level = self.redirect
                age = (self.ordinal(rob) - self.ordinal(target)) % (2*self.rob)
                if 0 < age < self.rob or (age == 0 and level):
                    self.opportunities["A4"].add(key)
                else:
                    self.count["redirect_scope_unknown"] += 1
        del self.active[uid]

    def service(self, event, a):
        if event == "WAIT":
            cycle, visible, base, extra, token = a
            require(self.timer is None and visible >= 2 and 0 <= base <= base+extra <= 1000,
                    "invalid timer")
            self.timer = cycle + base + extra, token
        elif event == "SELECT":
            cycle, visible, token, source, kind = a
            require(self.response is None and visible > 0, "overlapping service")
            if self.timer:
                require(cycle == self.timer[0], "timer drift")
                self.count["reselected"] += token != self.timer[1]
                self.timer = None
            self.response = token, source, 0, None
        else:
            token, source, beat, total = a
            require(self.response and self.response[:3] == (token, source, beat)
                    and beat < total and self.response[3] in (None, total), "D beat identity")
            self.response = None if beat + 1 == total else (token, source, beat + 1, total)

    def ordinal(self, tag):
        require(tag < 512 and tag & 255 < self.rob, "invalid tag")
        return (tag >> 8) * self.rob + (tag & 255)

    def raw_candidate(self, tick, ev, a):
        # 只做筛选。最终违例还需要撤回时序、依赖与写回判据。
        if ev == "P":
            self.addr_head = hexval(a[0])
            return
        rob = hexval(a[0])
        key = self.tags.get(rob)
        if not key or self.active.get(key[0]) != key:
            self.count["raw_unknown"] += 1
            return
        if ev == "Q":
            if a[4:6] == ["1", "1"]:
                pa, mask = map(hexval, a[2:4])
                self.raw[(key, pa >> 4, mask)] = tick
        elif ev == "S" and a[3:] == ["0", "0"]:
            pa, mask = map(hexval, a[1:3])
            for (load, block, enabled), query_tick in list(self.raw.items()):
                if load in self.canceled or key[0] - load[0] >= 2*self.rob:
                    del self.raw[load, block, enabled]
                    continue
                if query_tick >= tick or (block >> 2) != (pa >> 6):
                    continue
                overlap = block == pa >> 4 and bool(enabled & mask)
                gap = key[0] - load[0]
                if gap < 0 and overlap and self.active.get(load[0]) == load and self.ids[load][0] != self.addr_head:
                    scene = "A3"
                elif gap >= self.rob and load in self.terminal_time:
                    scene = "A2" if overlap else "A5"
                else:
                    continue
                self.raw_candidates.append([scene, *load, *key, query_tick, tick, block, enabled, pa, mask])

    def hardware(self, tick, ev, a):
        require(tick >= self.tick, "tick order")
        self.tick = tick
        lengths = {"P": 3, "X": 3, "T": 1, "R": 2, "M": 11, "B": 7, "E": 6,
                   "Q": 7, "V": 1, "S": 5, "L": 1, "F": 3, "W": 4}
        require(len(a) == lengths.get(ev), "hardware schema")
        if ev in ("P", "Q", "S"):
            self.raw_candidate(tick, ev, a)
        self.count["HW."+ev] += 1
        if ev == "E":
            rob, idx, fu, alloc, count, sq = map(hexval, a)
            require(alloc in (1, 2), "unsupported enq kind")
            q = "S" if alloc == 2 else "L"
            key, num, ptr, target, launch = self.enq.pop((rob, idx, q))
            require(num == count and (q == "L" or ptr == sq) and self.sample == launch
                    and (not target or target == self.sample+1), "launch handshake")
            self.accepted.add(key)
        elif ev == "R":
            self.count["redirect_while_committed_vlq"] += len(self.pending_vec_loads)
            if self.smb:
                self.count["redirect_during_split"] += 1
            self.redirect = self.sample, hexval(a[0]), hexval(a[1])
        elif ev == "X":
            self.exception = hexval(a[1]) if a[0] == "1" else None
        elif ev == "M":
            if a[:3] != ["1", "1", "0"]:
                self.smb = None
                return
            rob, sq = map(hexval, a[3:5])
            slot = "S", sq & 63
            rec = self.slots.owners.get(slot)
            if not rec or rec[0] != (sq >> 6)*self.slots.sizes["S"] + (sq & 63):
                self.smb = None
                self.count["unbound_smb"] += 1
                return
            owner = rec[1][:2]
            require(self.ids[owner][0] == rob, "SMB tag")
            ident = owner, rec[2], rob, sq, hexval(a[9])
            if not self.smb or self.smb[0] != ident:
                self.smb = ident, {}
        elif ev == "B" and not self.smb:
            self.count["unbound_split"] += 1
        elif ev == "B" and self.smb and a[4:] == ["0", "0", "0"]:
            ident, parts = self.smb
            if tuple(map(hexval, a[:2])) != ident[2:4]:
                self.count["unbound_split"] += 1
                return
            side, pa = map(hexval, a[2:4])
            require(side in (0, 1), "split side")
            vpn = (ident[4] >> 12) + side
            if vpn not in self.mapping:
                self.count["missing_map"] += 1
                return
            require(self.mapping[vpn] == pa >> 12, "split PPN mismatch")
            if side in parts:
                require(parts[side][0] == pa, "split address drift")
                return
            parts[side] = pa, tick
            if len(parts) == 2 and parts[0][1] < parts[1][1]:
                delta = (parts[1][0] >> 12) - (parts[0][0] >> 12)
                self.count["adjacent" if abs(delta) == 1 else "discrete" if delta else "alias"] += 1
                self.pairs.append([*ident, *parts[0], *parts[1], delta])

    def audit_rm(self, log):
        require(re.findall(r"\+ntb_random_seed=(\d+)\b", log) == [str(self.seed)], "log seed")
        result = analyze(log, self.size, False)
        for hit in result["chain"]:
            for role, prefix in (("writer", "w"), ("reader", "r")):
                uid = int(hit[role])
                key = uid, int(hit[prefix+"_epoch"])
                require(self.finished[uid] == (key, 0) and self.ids[key][0] == hexval(hit[prefix+"_rob"])
                        and key in self.issued and key in self.accepted, "F3 identity")
        return result["chain"]


def report(path, log=None):
    trace = Trace()
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    try:
        with path.open() as stream:
            trace.parse(stream)
        chain = trace.audit_rm(log.read_text()) if log else []
    except (ValueError, KeyError, IndexError, StopIteration, RuntimeError, AssertionError) as problem:
        return dict(valid=False, sha256=digest, at=trace.seq, reason=str(problem), diagnostic=trace.count)
    return dict(valid=True, sha256=digest, seed=trace.seed, domain=trace.domain, events=trace.count,
                committed=len(trace.finished), accepted=len(trace.accepted), anchors=trace.anchors,
                pairs=trace.pairs, slots=trace.slots.history, chain=chain, reuse=trace.reuse,
                raw_candidates=trace.raw_candidates, time=trace.time, records=trace.seq,
                windows={s: sorted(v) for s, v in trace.opportunities.items()})


if __name__ == "__main__":
    cli = argparse.ArgumentParser()
    cli.add_argument("trace", type=Path)
    cli.add_argument("--log", type=Path)
    cli.add_argument("--output", type=Path, required=True)
    args = cli.parse_args()
    result = report(args.trace, args.log)
    args.output.write_text(json.dumps(result, ensure_ascii=False)+"\n")
    if not result["valid"]:
        raise SystemExit(result)
