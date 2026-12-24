#!/usr/bin/env python3
"""逐元素核对。公用账本验证执行代，Load 按 VA 匹配，禁止按预期 PA 选择事件。"""
import argparse
import hashlib
import json
from collections import Counter, defaultdict
from pathlib import Path

from common_feedback import Trace, require, hexval
from summarize_dual_rm import analyze

KINDS = {"VX": 17, "VI": 8, "VD": 3, "VR": 7, "VW": 5, "VL": 11, "VB": 12, "VS": 8, "VEND": 2}


def unordered_explain(writes, observed):
    """每个元素原子提交时，从最后一个写者反推整组可行性。仅用于有此保证的模型。"""
    remaining = set(observed)
    if set().union(*(set(w) for w in writes)) != remaining:
        return False
    while remaining:
        for w in writes:
            touched = remaining & w.keys()
            if touched and all(w[p] == observed[p] for p in touched):
                remaining.difference_update(touched)
                break
        else:
            return False
    return True


def forwarded_pa(identity, translation, forwarding):
    """独立前递接口的校准模型。V2 实际追踪不生成此前递证据。"""
    if translation is None or forwarding is None:
        return None
    owner, va, pa = translation
    read_id, read_va, writer, source_pa, consumed = forwarding
    if owner != identity or read_id != identity or read_va != va or not consumed or writer is None:
        return None
    require(pa == source_pa, "forward PA mismatch")
    return pa


def order_of(samples):
    """同拍无已证明的端口优先级。元素拆分后须等前一元素的所有片段。"""
    if len(samples) < 2:
        return "NO_PAIR"
    last = None
    ambiguous = False
    for pos in sorted(samples):
        group = samples[pos]
        if last is not None:
            if min(group) < last:
                return "INVERTED"
            ambiguous |= min(group) == last
        last = max(group)
    return "SAME_CYCLE" if ambiguous else "INCREASING"


def fof_result(first_fault, vl, final, trap, tail, lo, hi):
    require(trap == (first_fault == 0) and tail == (not trap), "FOF exception or tail")
    require(lo <= final <= hi <= vl and (not trap or final == vl), "FOF interval")
    if first_fault is None:
        return "no_fault"
    if trap:
        return "element_zero"
    return "equal" if first_fault == final else "interval_only"


def split_piece(address, width, final):
    """V2 LoadMisalignBuffer 在 16B 边界两侧分别向上取整到 1/2/4/8B。"""
    boundary = (address & ~15) + 16
    n = address + width - boundary if final else boundary - address
    require(0 < n < width, "not a split element")
    size = 1 << (n-1).bit_length()
    va = boundary if final else boundary-size
    return va, ((1 << size)-1) << (va & 15)


def check_group(header, rows):
    uid, epoch, rob, store, form, mode, vl, final, fault, boundary, trap, lo, hi, start, vm, table, reset = header
    prefix = "store" if store else "load"
    c = Counter(macros=1)
    issues = {}
    samples = defaultdict(set)
    fifo = defaultdict(set)
    def issue(kind, detail):
        c[kind] += 1
        issues.setdefault(kind, detail)
    require(form in range(1, 5) and mode in range(4) and (form == 1 or not mode), "form")
    require(len(rows["VI"]) == 1, "missing or duplicate input")
    mask, stride, width, flows, data_count, tail, nf, eew = rows["VI"][0]
    require(width in (1, 2, 4, 8) and flows and data_count, "input geometry")
    count = {2: (nf+1)*16//width, 3: (vl+7)//8}.get(form, vl)
    if form == 4:
        status = fof_result(boundary if fault else None, vl, final, trap, tail, lo, hi)
        c["fof_"+status] += 1
        if not vm and not mask & 1:
            c["fof_zero_masked"] += 1
    else:
        require(not tail and final == vl and trap == fault, "unexpected tail or trap")
    if start:
        c["vstart_"+("middle" if start < vl else "equal" if start == vl else "greater")] += 1
    if form == 3 and store:
        c["vsm_vl_"+str(vl)] += 1
    if mode == 2 and not stride:
        c[prefix+"_zero_stride"] += 1
    active = {i for i in range(start, count) if vm or mask >> i & 1}
    if fault:
        require(boundary in active, "fault in inactive element")
        c[prefix+"_fault"] += 1
    required = {(i, b) for i in active if (not fault or i < boundary)
                and (form != 4 or i < final) for b in range(width)}
    c[prefix+"_required"] += len(required)
    if not required:
        c[prefix+"_empty"] += 1
    by_va = {}
    ref = {}
    addresses = {}
    seen = set()
    for pos, off, data, va, valid, pa, exception in rows["VR"]:
        key = pos, off
        require(key not in seen and pos in active and off < width and data < data_count, "VR identity")
        seen.add(key)
        if key not in required:
            continue
        if not valid or exception:
            issue("missing_translation", [pos, off])
            continue
        require(data == pos // (flows if mode else 16//width), "DATA projection")
        lookup = data, va, pos if mode else None
        require(lookup not in by_va, "ambiguous VA")
        by_va[lookup] = key
        ref[key] = data, va, pa
        if not off:
            addresses[pos] = va
    if len(set(addresses.values())) < len(addresses):
        c[prefix+"_duplicate_va"] += 1
    if any(0 < y-x < width for x,y in zip(sorted(addresses.values()), sorted(addresses.values())[1:])):
        c[prefix+"_partial_va"] += 1
    matched = set()
    if not store:
        require(not rows["VS"] and not rows["VW"], "write attributed to Load")
        handshakes = set()
        for event in ("VL", "VB"):
            for row in rows[event]:
                tick, port, data, va, pa, bits, elem, inside, vector, replay, lq = row[:11]
                require(vector == 1 and bits < 65536 and data < data_count, "Load probe")
                require((tick, port) not in handshakes, "duplicate Load sample")
                handshakes.add((tick, port))
                if event == "VB":
                    qual = row[11]
                    require(qual & 0xc0 == 0xc0 and not qual & 0x2000, "MAB qualifier")
                    if not (qual & 0x100):
                        c["split_retry"] += 1
                        continue
                    c["split_returns"] += 1
                    # 分片输出不保留原 elemIdx，必须经分配代、DATA 和 LQ 反解。
                    pos = rows["LQ"].get((data, lq))
                    if pos is None or pos not in addresses or not mode:
                        issue("split_owner_missing", [tick, data, lq])
                        continue
                    elem = pos
                    start_va, legal = split_piece(addresses[pos], width, bool(qual & 0x400))
                    if start_va != va or bits != legal:
                        issue("split_shape", [tick, pos, hex(va), hex(bits), hex(legal)])
                        continue
                c["load_replay_return"] += replay
                for b in range(16):
                    if not bits >> b & 1:
                        continue
                    v, p = (va & ~15)+b, (pa & ~15)+b
                    key = by_va.get((data, v, elem if mode else None))
                    if key is None:
                        if event == "VB" and not addresses[elem] <= v < addresses[elem]+width:
                            c["split_overfetch"] += 1
                            continue
                        if fault or form == 4 and final < vl:
                            c["outside_prefix_observed"] += 1
                        else:
                            issue("unbound_load", [tick, port, data, elem, hex(v)])
                        continue
                    if key in matched:
                        issue("duplicate_load", [tick, port, *key])
                        continue
                    matched.add(key)
                    samples[key[0]].add(tick)
                    expected = ref[key][2]
                    if p != expected or (va ^ pa) & 15:
                        issue("wrong_pa", [*key, hex(v), hex(expected), hex(p), tick, port])
                    else:
                        c["load_equal"] += 1
                        c["split_equal"] += event == "VB"
    else:
        require(not rows["VL"] and not rows["VB"], "Load attributed to Store")
        writes = {}
        for pos, off, data, pa, value in rows["VW"]:
            key = pos, off
            require(key in ref and key not in writes and
                    (data, pa) == (ref[key][0], ref[key][2]), "write without reference")
            writes[key] = value
        dest = defaultdict(list)
        for key in writes:
            data, va, pa = ref[key]
            dest[data, pa, key[0] % flows if mode else None].append(key)
        handshakes = set()
        for tick, port, data, base, bits, word, sq, attempt in rows["VS"]:
            require((tick, port) not in handshakes and data < data_count and bits < 1 << 64,
                    "duplicate or invalid SQ event")
            handshakes.add((tick, port))
            for b in range(64):
                if not bits >> b & 1:
                    continue
                pa = (base & ~15)+b
                candidates = dest[data, pa, sq if mode else None]
                if len(candidates) != 1 or candidates[0] in matched:
                    issue("extra_write", [tick, port, data, sq, hex(pa)])
                    continue
                key = candidates[0]
                matched.add(key)
                samples[key[0]].add(tick)
                # DatamoduleResultBuffer.sv 122–127、271–286，deq0 是队首，deq1 是下一项。
                require(port in (0,1), "SQ result buffer lane")
                fifo[key[0]].add((tick,port))
                value = word >> (8*b) & 255
                if value != writes[key]:
                    issue("wrong_write", [*key, hex(pa), writes[key], value, tick])
                else:
                    c["store_equal"] += 1
    for key in sorted(required - matched):
        issue(prefix+"_missing", list(key))
    if mode == 3:
        order = "MISSING" if required - matched else order_of(samples)
        c[prefix+"_local_"+order] += 1
        if store:
            local = "MISSING" if required - matched else order_of(fifo)
            c["store_fifo_"+local] += 1
            if local == "INVERTED":
                issue("fifo_inversion", {i:sorted(ticks) for i,ticks in fifo.items()})
        if order == "INVERTED":
            issue("order_inversion", {i:sorted(ticks) for i,ticks in samples.items()})
    if required and not issues:
        c[prefix+"_complete"] += 1
    if len({v >> 12 for _,v,_ in ref.values()}) > 1:
        c[prefix+"_cross_page"] += 1
        if not issues and any(abs(y-x) > 1 for x,y in zip(
                sorted({p >> 12 for _,_,p in ref.values()}), sorted({p >> 12 for _,_,p in ref.values()})[1:])):
            c[prefix+"_discrete_complete"] += 1
    return c, issues


class ElementTrace(Trace):
    def __init__(self):
        super().__init__()
        self.outcomes = Counter()
        self.groups = {}
        self.header = None
        self.problems = {}
        self.opcodes = Counter()
        self.inputs = {}
        self.alloc = defaultdict(dict)
        self.store_slots = defaultdict(dict)
        self.effects = defaultdict(set)
        self.ports = {}
        self.fires = {}
        self.pending_stale = defaultdict(list)
        self.accepted_data = set()
        self.std = defaultdict(list)
        self.fault_returns = defaultdict(list)

    def parse(self, lines):
        super().parse(lines)
        require(not self.pending_stale, "unresolved stale fire")
        return self

    def hardware(self, tick, ev, a):
        if ev != "E":
            return super().hardware(tick, ev, a)
        rob, idx, _, alloc, _, _ = map(hexval, a)
        queue = "S" if alloc == 2 else "L"
        key = self.enq[rob, idx, queue][0]
        super().hardware(tick, ev, a)
        self.accepted_data.add((key, idx, queue))

    def macro(self, ev, a):
        if ev not in ("VISSUE", "CANCEL", "COMMIT"):
            return super().macro(ev, a)
        key = uid, epoch = tuple(map(int, a[:2]))
        if ev == "VISSUE" and int(a[7]) == 2:
            kind, data, replay, lane, tick, _ = map(int, a[2:])
            require(self.active.get(uid) == key and key in self.accepted, "stale owner")
            rob, op, _ = self.ids[key]
            require(kind == 0 and op in (10, 11) and lane in (0, 1)
                    and tick == self.sample and data >= 0 and replay >= 0, "stale identity")
            require(self.ports.get((tick, lane), ())[:2] == (rob, data), "stale port")
            require((key, data, "S" if op == 11 else "L") in self.accepted_data,
                    "stale DATA missing allocation/handshake")
            attempt = (key, ev, kind, data, replay)
            require(attempt not in self.attempts, "duplicate attempt")
            self.attempts.add(attempt)
            self.pending_stale[key].append(tick)
            return
        if key in self.pending_stale:
            require(ev == "CANCEL" and self.redirect is not None, "stale fire without cancellation")
            sample, target, level = self.redirect
            require(level in (0, 1) and sample + 1 == self.sample
                    and all(t + 1 == sample for t in self.pending_stale[key]), "stale redirect timing")
            age = (self.ordinal(self.ids[key][0]) - self.ordinal(target)) % (2*self.rob)
            require(0 < age < self.rob or (age == 0 and level == 1), "stale redirect scope")
            super().macro(ev, a)
            self.outcomes["stale_canceled_fire"] += len(self.pending_stale.pop(key))
            return
        return super().macro(ev, a)

    def event(self, ev, a):
        if ev in ("VPORT","VSTD","VFAULT","ALLOC","VISSUE"):
            require(self.header is None, "interleaved hardware event")
        if ev == "ALLOC" and a[0] == "L":
            uid, epoch, data, flag, pos, count, target = map(int, a[1:])
            size = self.slots.sizes["L"]
            for off in range(count):
                ptr = (flag*size+pos+off) % (size*2)
                raw = ((ptr // size) << 7) | (ptr % size)
                self.alloc[uid,epoch][data, raw] = data*count + off
        if ev == "ALLOC" and a[0] == "S":
            uid, epoch, data, flag, pos, count, target = map(int,a[1:])
            super().event(ev, a)
            for off in range(count):
                slot = (pos + off) % self.slots.sizes["S"]
                ptr, owner, gen, serial = self.slots.owners["S",slot]
                self.store_slots[uid,epoch][data,off] = (slot,gen,data)
            return
        if ev == "VPORT":
            require(len(a)==11, "VPORT schema")
            lane, *payload = map(hexval, a)
            k = self.sample + 1, lane
            require(k not in self.ports, "duplicate VPORT")
            self.ports[k] = tuple(payload)
            return
        if ev == "VISSUE":
            uid, epoch, kind, data, replay, lane, tick, rc = map(int,a)
            k = tick, lane
            require(k not in self.fires, "duplicate lane fire")
            self.fires[k] = (uid, epoch), kind, data, replay
        if ev == "VSTD":
            require(len(a)==4, "VSTD schema")
            lane, sq, op, word = map(hexval, a)
            entry = self.slots.owners.get(("S",sq & 63))
            if not entry or entry[0] != (sq >> 6)*self.slots.sizes["S"]+(sq & 63):
                self.outcomes["unbound_std"] += 1
            else:
                ptr, owner, generation, serial = entry
                require(self.ids[owner[:2]][1] == 11, "STD on non-vector slot")
                self.std[owner[:2]].append((self.sample, lane, sq, generation, owner[2], word))
            return
        if ev == "VFAULT":
            require(len(a)==7, "VFAULT schema")
            port, rob, lq, data, elem, vstart, va = map(hexval, a)
            entry = self.slots.owners.get(("L",lq & 127))
            if (not entry or entry[0] != (lq >> 7)*self.slots.sizes["L"]+(lq & 127)
                    or self.ids[entry[1][:2]][0] != rob or entry[1][2] != data):
                self.outcomes["unbound_fault"] += 1
            else:
                self.fault_returns[entry[1][:2]].append((self.sample, data, elem, vstart, va))
            return
        if ev not in KINDS:
            require(self.header is None, "interleaved element group")
            return super().event(ev, a)
        require(len(a) == KINDS[ev], "schema "+ev)
        hex_fields = {"VX": (2,), "VI": (0,1), "VD": (1,2), "VR": (3,5,6), "VW": (3,4),
                      "VL": range(3,11), "VB": range(3,12), "VS": (3,4,5)}
        values = tuple((hexval if i in hex_fields.get(ev, ()) else int)(v) for i,v in enumerate(a))
        require(min(values) >= 0, "negative field")
        if ev == "VX":
            require(self.header is None and values[:2] not in self.groups, "duplicate group")
            self.header = values
            self.rows = defaultdict(list)
        elif ev == "VEND":
            h = self.header
            require(h and h[:2] == values and self.domain == (h[-1],h[-2]), "wrong domain")
            require(self.ids[values][:2] == (h[2],10+h[3]), "owner ROB or direction")
            self.rows["LQ"] = self.alloc.pop(values, {})
            counts, issues = check_group(h, self.rows)
            self.inputs[values] = h, self.rows["VI"][0], self.rows["VD"]
            for tick, port, data, base, bits, word, offset, attempt in self.rows["VS"]:
                if bits:
                    self.effects[values].add(self.store_slots[values][data,offset])
            self.outcomes.update(counts)
            self.groups[values] = h[10]
            op = {2:"whole",3:"mask",4:"fof"}.get(h[4], ("unit","unordered","strided","ordered")[h[5]])
            self.opcodes[("vs_" if h[3] else "vl_")+op] += 1
            if issues:
                self.problems[str(values)] = issues
            self.audit_geometry(values,h,self.rows["VI"][0],self.rows["VD"],self.rows["VR"])
            self.header = None
        else:
            require(self.header is not None, "orphan "+ev)
            self.rows[ev].append(values)

    def audit_geometry(self, key, h, info, data_rows, references):
        # 根据已冻结首发操作数重新展开。仅核对有权限且已翻译的字节。
        base = self.ids[key][2]
        mode = h[5]
        stride, width, index_width = info[1], info[2], 8 << info[7]
        for pos, off, data, va, valid, pa, exception in references:
            if not valid or exception:
                continue
            offset = pos*width
            if mode == 2:
                offset = pos*stride
            if mode in (1,3):
                offset = (data_rows[data][1] >> ((pos*index_width) % 128)) & ((1 << index_width)-1)
            require(va == (base+offset+off) % (1 << 64), "VA projection")
            ppn = self.mapping.get(va >> 12)
            if ppn is None:
                self.problems.setdefault(str(key), {})["map_missing"] = hex(va)
                self.outcomes["map_missing"] += 1
                continue
            require(pa == ((ppn << 12) | (va & 4095)), "mapping disagreement")
            self.outcomes["geometry_checked"] += 1

    def audit_inputs(self):
        # DUT 端在上升沿前取值，正式 fire 在同一沿更新样本号之后发布。
        require(self.ports.keys() == self.fires.keys(), "port/fire bijection")
        c = self.outcomes
        tails = Counter()
        replay_stores = set()
        for k, (key, kind, data, replay) in self.fires.items():
            rob, idx, opcode, start, vl, src1, mask, vm, part, replay_mask = self.ports[k]
            require(self.ids[key][0] == rob and idx == data, "port identity")
            if key in self.canceled:
                c["canceled_port"] += 1
                continue
            header, info, operands = self.inputs[key]
            require(len(operands) == info[4] and [row[0] for row in operands] == list(range(info[4])),
                    "operand snapshots")
            store, form, mode = header[3:6]
            code = ((1+store) << 7) | (mode << 5) | (0,0,8,11,16)[form]
            source = info[1] if mode == 2 else operands[data][1] if mode in (1,3) else 0
            require((opcode,start,vl,vm) == (code,header[13],header[6],header[14]) and
                    (src1,mask) == ((0,0) if kind else (source,info[0])), "port payload")
            c["port_checked"] += 1
            if kind:
                tails[key] += 1
            if part:
                require(replay > 0 and not kind, "partial replay without attempt")
                c["partial_replay"] += 1
                if store:
                    replay_stores.add(key)
        for key, (h, info, operands) in self.inputs.items():
            require(tails[key] == info[5], "FOF tail consumption")
            if h[4] == 4 and h[8]:
                faults = self.fault_returns[key]
                if not any(x[3] == h[9] for x in faults):
                    self.problems.setdefault(str(key), {})["missing_fof_fault"] = h[9]
                    c["missing_fof_fault"] += 1
                else:
                    c["fof_fault_position"] += 1
                    if h[9] and not info[0] & 1:
                        c["fof_masked_zero_later"] += 1
                    if h[9] == 0 and any(row[3] and row[0] < min(
                            r[0] for r in faults if r[3] == 0) for row in faults):
                        c["fof_zero_late_candidate"] += 1
        for key, std in self.std.items():
            if key in self.canceled:
                c["canceled_std"] += len(std)
                continue
            require(key in self.inputs, "orphan STD")
            accepted = set()
            for tick, lane, sq, generation, data, word in std:
                tag = sq & 63, generation, data
                if tag in accepted:
                    c["duplicate_std"] += 1
                    self.problems.setdefault(str(key), {})["duplicate_std"] = [tick, *tag]
                accepted.add(tag)
            c["std_unique"] += len(accepted)
            if key in replay_stores:
                c["replayed_store_with_std"] += 1
        for key, effects in self.effects.items():
            accepted = {(sq & 63,gen,data) for _,_,sq,gen,data,_ in self.std[key]}
            missing = effects - accepted
            c["effect_with_std"] += len(effects & accepted)
            if missing:
                c["missing_std"] += len(missing)
                self.problems.setdefault(str(key), {})["missing_std"] = sorted(missing)
        if c["unbound_std"] or c["unbound_fault"]:
            self.problems["unbound"] = [c["unbound_std"],c["unbound_fault"]]

    def finish(self, log):
        require("+vec_element_trace=1" in log.split("Command: ",1)[-1].splitlines()[0].split(),
                "element trace not enabled")
        chain = self.audit_rm(log)
        rm = analyze(log, self.size, False)
        expected = {key:trap for key,trap in self.finished.values() if self.ids[key][1] in (10,11)}
        require(self.header is None and self.groups == expected, "missing, canceled or stale vector group / trap")
        require(all(key in self.issued and key in self.accepted for key in expected), "issue chain")
        require(self.opcodes == Counter({k:v for k,v in rm["compared"].items() if k.startswith("v")}),
                "type accounting")
        self.audit_inputs()
        c = self.outcomes
        failed = c["fifo_inversion"] + c["order_inversion"] + c["duplicate_std"] + c["wrong_pa"] + c["extra_write"] + c["wrong_write"]
        status = "FAIL" if failed else "INCOMPLETE" if self.problems else "CHECKED"
        if not c["load_required"] and not c["store_required"] and not failed:
            status = "NO_SAMPLE" if not self.problems else "INCOMPLETE"
        return dict(seed=self.seed, result=status, counts=c, problems=self.problems,
                    types=self.opcodes, chain=chain, canceled=len(self.canceled),
                    ordered_index_order="NOT_RUN", load_PA_full="NOT_RUN",
                    scope="qualified S3/MAB bytes and SQ transfers; local order only")


def report(events, log):
    trace = ElementTrace()
    try:
        with events.open() as stream:
            trace.parse(stream)
        answer = trace.finish(log.read_text())
    except (ValueError, KeyError, IndexError, StopIteration, RuntimeError, AssertionError) as problem:
        answer = dict(result="INVALID", at=trace.seq, reason=str(problem))
    answer.update(events_sha256=hashlib.sha256(events.read_bytes()).hexdigest(),
                  log_sha256=hashlib.sha256(log.read_bytes()).hexdigest())
    return answer


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("events", "log", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    result = report(args.events, args.log)
    args.output.write_text(json.dumps(result, ensure_ascii=False, indent=2)+"\n")
    print(result["result"], result.get("reason", ""), result.get("counts", {}))
    raise SystemExit({"CHECKED":0, "NO_SAMPLE":2, "INCOMPLETE":3}.get(result["result"], 1))
