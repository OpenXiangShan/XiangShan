#!/usr/bin/env python3

import argparse
from collections import Counter, defaultdict, deque
from contextlib import closing
import os
from pathlib import Path
import sqlite3
import subprocess


CASES = {
    "DIRECT": (1, -16, ()),
    "SUPPORTED": (2, 0, (-16,)),
    "TWO_STEPS": (3, 0, (-8, -8)),
    "LONG_CHAIN": (0, 0, ()),
    "TWO_SOURCES": (0, 0, ()),
    "TWO_SOURCES_RIGHT": (0, 0, ()),
    "TWO_SOURCES_BOTH": (0, 0, ()),
    "FP_PRODUCER": (0, 0, ()),
    "INDEPENDENT_REUSE": None,
}
LLDP_SPATIAL = {"lldp-spatial", "lldp-spatial-address"}
TP_COLD = {"tp-replay-cold", "tp-full"}
LLDP_REQUEST = 5
TP_REQUEST = 6
LLDP_SOURCES = ("demand", "spatial", "chain")


def symbol_addresses(elf):
    nm = os.environ.get("CROSS_COMPILE", "riscv64-linux-gnu-") + "nm"
    symbols = {}
    for line in subprocess.check_output([nm, "-n", elf], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3:
            address, _, name = fields
            symbols[name] = int(address, 16)
    return symbols


def check_trace(db, elf):
    expected = CASES[elf.stem]
    symbols = symbol_addresses(elf)
    producer_pc = symbols["dependence"]
    consumer_pc = symbols["dependent_load"]
    samples = db.execute("""
        SELECT PRODUCER, LENGTH, DISPLACEMENT,
               STEPS_0_OP, STEPS_0_IMMEDIATE, STEPS_0_WORD,
               STEPS_1_OP, STEPS_1_IMMEDIATE, STEPS_1_WORD
        FROM L1DataPrefetchDependence0 WHERE CONSUMER = ? ORDER BY ID
    """, (consumer_pc,)).fetchall()
    if bool(samples) != (expected is not None):
        raise ValueError(f"consumer PC {consumer_pc:#x}: {len(samples)} accepted dependence samples")
    if expected is not None:
        length, displacement, immediates = expected
        expected_steps = tuple((0, imm & 0xfff, 0) for imm in immediates)
        for producer, actual_length, disp, *fields in samples:
            steps = tuple(zip(fields[::3], fields[1::3], fields[2::3]))[:len(immediates)]
            if (producer, actual_length, disp, steps) != (producer_pc, length, displacement & 0xfff, expected_steps):
                raise ValueError(
                    f"consumer PC {consumer_pc:#x}: unexpected producer {producer:#x}, "
                    f"length {actual_length}, displacement {disp:#x}, steps {steps}"
                )

    columns = {row[1] for row in db.execute("PRAGMA table_info(L1DataPrefetchRequest0)")}
    owner_valid = "REQUEST_LLDPTRIGGER_BITS_ADDRESSREF_VALID"
    address = owner_valid if owner_valid in columns else "0"
    requests = db.execute(f"""
        SELECT REQUEST_PADDR, REQUEST_ALIAS, REQUEST_LLDPTRIGGER_VALID,
               REQUEST_LLDPTRIGGER_BITS_PC, REQUEST_LLDPTRIGGER_BITS_OFFSET,
               {address}
        FROM L1DataPrefetchRequest0 WHERE REQUEST_PF_SOURCE_VALUE = ? ORDER BY ID
    """, (LLDP_REQUEST,)).fetchall()
    target_lines = {symbols["consumer"] + i * 0x4000 for i in range(16)}
    if requests and expected is None:
        raise ValueError("independent loads emitted LLDP requests")
    for pa, alias, valid, pc, offset, _ in requests:
        if pa not in target_lines or alias != ((pa >> 12) & 3) or (valid, pc, offset) != (1, consumer_pc, 0):
            raise ValueError(f"unexpected L1 request: PA {pa:#x}, alias {alias}, PC {pc:#x}, offset {offset}")
    value_requests = sum(not row[-1] for row in requests)
    if bool(value_requests) != (expected is not None and expected[0] != 0):
        raise ValueError(f"unexpected value-replay count: {value_requests}")
    print(f"{elf.stem}: {len(samples)} dependences, {value_requests} value requests, "
          f"{len(requests) - value_requests} address requests")


def check_spatial(db, elf, version):
    symbols = symbol_addresses(elf)
    producer = symbols["lldp_producer_load"]
    consumer = symbols["lldp_consumer_load"]
    leaf = symbols["lldp_leaf_load"]
    address_fixture = elf.stem == "lldp-spatial-address"
    targets = {
        consumer: {symbols["consumer"] + 64 * i for i in range(128 if address_fixture else 1)},
        leaf: {symbols["leaf"]},
    }
    trained = set(db.execute("SELECT DISTINCT PRODUCER, CONSUMER FROM L1DataPrefetchDependence0"))
    missing = {(producer, consumer), (consumer, leaf)} - trained
    if missing:
        raise ValueError(f"missing trained PC pairs: {sorted(missing)}")

    columns = {row[1] for row in db.execute("PRAGMA table_info(L1DataPrefetchRequest0)")}
    address_ref = "REQUEST_LLDPTRIGGER_BITS_ADDRESSREF_VALID"
    has_address = version == "3.4.2"
    if (address_ref in columns) != has_address:
        raise ValueError(f"address prediction fields disagree with version {version}")
    address = address_ref if has_address else "0"
    requests = db.execute(f"""
        SELECT REQUEST_PADDR, REQUEST_ALIAS, REQUEST_LLDPTRIGGER_VALID,
               REQUEST_LLDPTRIGGER_BITS_PC, REQUEST_LLDPTRIGGER_BITS_OFFSET,
               REQUEST_LLDPTRIGGER_BITS_SOURCE, {address}
        FROM L1DataPrefetchRequest0 WHERE REQUEST_PF_SOURCE_VALUE = ? ORDER BY ID
    """, (LLDP_REQUEST,))
    seen = Counter()
    for pa, alias, valid, pc, offset, source, predicted_address in requests:
        if not valid or source not in range(len(LLDP_SOURCES)):
            raise ValueError(f"invalid LLDP trigger at {pa:#x}, source {source}")
        if pa not in targets.get(pc, ()) or offset != 0 or alias != ((pa >> 12) & 3):
            raise ValueError(f"unexpected LLDP target: PC {pc:#x}, PA {pa:#x}, alias {alias}, offset {offset}")
        seen[(source, predicted_address)] += 1

    for source, name in enumerate(LLDP_SOURCES):
        print(f"{name}: {seen[source, 0]} value requests, {seen[source, 1]} address requests")
    required = int(has_address and address_fixture)
    missing = [name for source, name in enumerate(LLDP_SOURCES) if seen[source, required] == 0]
    if missing:
        path = "address prediction" if required else "value replay"
        raise ValueError(f"missing {path} handshake for {', '.join(missing)}")


def check_tp(db, elf):
    symbols = symbol_addresses(elf)
    stride = 0x400040 if elf.stem == "tp-full" else 64
    targets = {symbols["dataset"] + stride * i for i in range(16)}
    requests = db.execute("""
        SELECT STAMP, REQUEST_PADDR, REQUEST_ALIAS, REQUEST_TEMPORALOWNER_PC, REQUEST_TEMPORALOWNER_CONTEXT,
               REQUEST_TEMPORALOWNER_RECORD_SLOT, REQUEST_TEMPORALOWNER_RECORD_GENERATION,
               REQUEST_TEMPORALOWNER_WRAPEPOCH
        FROM L1DataPrefetchRequest0 WHERE REQUEST_PF_SOURCE_VALUE = ? ORDER BY ID
    """, (TP_REQUEST,))
    accepted = defaultdict(deque)
    for stamp, pa, alias, *owner in requests:
        if pa not in targets or alias != ((pa >> 12) & 3) or owner[0] != symbols["tp_load"]:
            raise ValueError(f"unexpected TP request: PC {owner[0]:#x}, PA {pa:#x}, alias {alias}")
        accepted[(pa, alias, *owner)].append(stamp)
    if not accepted:
        raise ValueError("no TP request handshake")

    results = db.execute("""
        SELECT PADDR, VADDR, MSHR, ALLOCATED, CACHEHIT, MERGED, STAMP,
               OWNER_PC, OWNER_CONTEXT, OWNER_RECORD_SLOT, OWNER_RECORD_GENERATION, OWNER_WRAPEPOCH
        FROM L1DataPrefetchTemporalResult0 ORDER BY ID
    """)
    allocations = {}
    outcomes = Counter()
    for pa, va, mshr, allocated, hit, merged, stamp, *owner in results:
        alias = (va >> 12) & 3
        pending = accepted[(pa, alias, *owner)]
        if not pending or pending.popleft() > stamp:
            raise ValueError(f"TP result has no matching earlier request: PA {pa:#x}, owner {owner}")
        if allocated:
            key = (pa, *owner)
            if key in allocations:
                raise ValueError(f"cold target allocated twice: PA {pa:#x}, owner {owner}")
            allocations[key] = mshr, stamp
        outcomes["allocated" if allocated else "hit" if hit else "merged" if merged else "rejected"] += 1
    if any(accepted.values()):
        raise ValueError(f"{sum(map(len, accepted.values()))} TP requests have no DCache result")
    if not allocations:
        raise ValueError("no cold TP target allocated an MSHR")

    credit_fields = (
        "OWNER_PC", "OWNER_CONTEXT", "OWNER_RECORD_SLOT", "OWNER_RECORD_GENERATION", "OWNER_WRAPEPOCH",
        "SENT", "USEFUL", "TIMELY", "LEGACYUSEFUL", "LEGACYTIMELY", "ADJUSTRECORD",
    )
    line_fields = ", ".join(f"CREDIT_{field}" for field in credit_fields)
    emitted_fields = ", ".join(credit_fields)
    credits = db.execute(f"""
        SELECT PADDR, STAMP, {line_fields}, CREDIT_PRIORITY
        FROM L1DataPrefetchTemporalLineFeedback0 ORDER BY ID
    """)
    enqueued = Counter()
    sent, timely = defaultdict(list), defaultdict(list)
    for pa, stamp, *credit in credits:
        enqueued[tuple(credit)] += 1
        key = (pa, *credit[:5])
        was_sent, was_useful, was_timely = credit[5:8]
        if was_sent:
            sent[key].append(stamp)
        if was_useful and was_timely:
            timely[key].append(stamp)
    emitted = Counter(db.execute(f"""
        SELECT {emitted_fields}, CREDITPRIORITY FROM L1DataPrefetchTemporalFeedback0
    """))
    if enqueued != emitted:
        raise ValueError("TP line credits and feedback accepted by the prefetcher differ")
    if sent.keys() != allocations.keys() or timely.keys() != allocations.keys():
        raise ValueError("TP sent/timely feedback keys differ from allocated physical lines and owners")
    for (pa, *owner), (mshr, allocation) in allocations.items():
        key = (pa, *owner)
        if len(sent[key]) != 1 or len(timely[key]) != 1:
            raise ValueError(f"PA {pa:#x}, owner {owner} must have exactly one sent and timely credit")
        sent_stamp, = sent[key]
        timely_stamp, = timely[key]
        crossings = db.execute("""
            SELECT r.STAMP
            FROM L1DataPrefetchAcquire0 a
            JOIN L1DataPrefetchRefill0 r ON r.MSHR = a.MSHR AND r.PADDR = a.PADDR
            WHERE a.MSHR = ? AND a.PADDR = ? AND a.STAMP = ?
              AND r.STAMP BETWEEN a.STAMP AND ? AND r.READABLE = 1
        """, (mshr, pa, sent_stamp, timely_stamp)).fetchall()
        if allocation > sent_stamp or len(crossings) != 1:
            raise ValueError(f"PA {pa:#x}, owner {owner} did not cross one TileLink acquire and readable refill "
                             f"between allocation and timely feedback (MSHR {mshr})")
    print(f"{elf.stem}: {sum(outcomes.values())} TP results, {outcomes['hit']} cache hits, "
          f"{outcomes['merged']} merged, {outcomes['rejected']} rejected, "
          f"{len(allocations)} allocated lines with matched acquire, refill and feedback")


def main():
    parser = argparse.ArgumentParser(description="Check L1 LLDP or TP events for a directed ELF.")
    parser.add_argument("elf", type=Path)
    parser.add_argument("database", type=Path)
    parser.add_argument("--rtl-version", choices=("3.4.2", "3.5"))
    args = parser.parse_args()
    try:
        with closing(sqlite3.connect(args.database.resolve().as_uri() + "?mode=ro", uri=True)) as db:
            if args.elf.stem in LLDP_SPATIAL:
                if args.rtl_version is None:
                    parser.error("--rtl-version is required for LLDP spatial fixtures")
                check_spatial(db, args.elf, args.rtl_version)
            elif args.elf.stem in TP_COLD:
                check_tp(db, args.elf)
            else:
                check_trace(db, args.elf)
    except (KeyError, ValueError, sqlite3.Error, subprocess.CalledProcessError) as error:
        parser.exit(1, f"{args.elf.stem}: {error}\n")


if __name__ == "__main__":
    main()
