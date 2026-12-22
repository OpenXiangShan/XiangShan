#!/usr/bin/env python3
"""Configure the on-chip OpenTrace IP over JTAG/SBA and capture ATB transfers."""

import argparse
import hashlib
import json
import os
import platform
from pathlib import Path
import re
import shutil
import struct
import subprocess
import sys
import time

SOURCE = Path(__file__).resolve().parent
XIANGSHAN = SOURCE.parents[1]
WORKSPACE = XIANGSHAN.parent
OPEN_TRACE = WORKSPACE / "traceext-source" / "OpenTrace"
DEFAULT_OPENOCD = WORKSPACE / "debugext-source/toolchain/openocd/bin/openocd"
if not DEFAULT_OPENOCD.is_file() and shutil.which("openocd"):
    DEFAULT_OPENOCD = Path(shutil.which("openocd"))
sys.path.insert(0, str(OPEN_TRACE))

from decoder.__main__ import load_config
from decoder.artifacts import readable
from decoder.discovery import read_snapshot
from decoder.image import ProgramImage
from decoder.tests.run_xiangshan_sba import RPC, capture_discovery, free_port, listening, stop
from jtag_sba import DMI, DebugHart, SystemBus, openocd_config


ENTRY = 0x80000000
EXIT = 0x80001CA0
ENCODER, FUNNEL, ATB = 0x20000000, 0x20010000, 0x20020000
ATB_ID = 42
ATB_BEAT = re.compile(r"\[opentrace-atb\]\s+id=\s*(\d+)\s+bytes=\s*(\d+)\s+data=0x([\da-fA-F]+)")
COMMIT = re.compile(
    r"\[opentrace-commit\]\s+hart=\s*(\d+)\s+cycle=\s*(\d+)\s+slot=\s*(\d+)"
    r"\s+pc=0x([\da-fA-F]+)\s+count=\s*(\d+)\s+instr=0x([\da-fA-F]+)"
)
ENTRY_TRACE = re.compile(
    r"\s+entry_type=\s*(\d+)\s+entry_halfwords=\s*(\d+)\s+entry_lastsize=\s*(\d+)"
)
TRACE_GROUP = re.compile(
    r"\[opentrace-group\]\s+hart=\s*(\d+)\s+group=\s*(\d+)\s+priv=\s*(\d+)"
    r"\s+pc=0x([\da-fA-F]+)\s+type=\s*(\d+)\s+halfwords=\s*(\d+)\s+lastsize=\s*(\d+)"
)


def write_json(path, data):
    path.write_text(json.dumps(readable(data), indent=2) + "\n")


def wait_for(predicate, processes, timeout, message):
    deadline = time.monotonic() + timeout
    while not predicate():
        if any(process.poll() is not None for process in processes):
            raise RuntimeError(f"Process exited while waiting for {message}")
        if time.monotonic() >= deadline:
            raise TimeoutError(f"Timed out waiting for {message}")
        time.sleep(0.2)


class ExaminedTarget:
    """Optional use of OpenOCD's generic RISC-V target commands."""

    def __init__(self, rpc):
        self.rpc = rpc
        rpc.run("riscv mem_access sysbus")
        rpc.run("wait_halt 120000")
        self.sbcs = int(rpc.run("riscv dmi_read 0x38").strip(), 0)
        if not self.sbcs & 4:
            raise RuntimeError("Debug Module does not support 32-bit SBA access")
        self.breakpoint = None

    def read(self, address):
        return int(self.rpc.run(f"read_memory 0x{address:x} 32 1 phys").strip(), 0)

    def write(self, address, value):
        self.rpc.run(f"write_memory 0x{address:x} 32 {{0x{value:x}}} phys")

    def register(self, name):
        match = re.search(r":\s*(0x[\da-fA-F]+)", self.rpc.run("reg " + name))
        if not match:
            raise RuntimeError(f"Missing register {name}")
        return int(match.group(1), 16)

    def read_pc_and_dcsr(self):
        return self.register("pc"), self.register("dcsr")

    def read_gpr(self, index):
        return self.register("a0" if index == 10 else f"x{index}")

    def set_breakpoint(self, address):
        self.rpc.run(f"bp 0x{address:x} 4 hw")
        self.breakpoint = address
        return {"address": hex(address)}

    def clear_breakpoint(self):
        self.rpc.run(f"rbp 0x{self.breakpoint:x}")
        self.breakpoint = None

    def resume(self, pc=None):
        self.rpc.run("resume" if pc is None else f"resume 0x{pc:x}")

    def wait_halted(self, timeout):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if self.rpc.run("xs.cpu arp_poll; xs.cpu curstate").strip() == "halted":
                return
            time.sleep(1)
        raise TimeoutError("Hardware breakpoint was not reached")


def collect(directory, emu, image, openocd, probe_only=False, examine_target=False):
    started = time.monotonic()
    flash = directory / "flash-hold.bin"
    # Match the default KMHv3 flash initialization, then hold at a self-jump.
    flash.write_bytes(struct.pack("<6I", 0x74446073, 0x0010029B, 0x02A29313,
                                  0x30033073, 0x01F29293, 0x0000006F))
    if image.read_bytes()[EXIT - ENTRY:EXIT - ENTRY + 4] != bytes.fromhex("6b000500"):
        raise ValueError("Unexpected CoreMark exit instruction")
    rbb_port, tcl_port = free_port(), free_port()
    while tcl_port == rbb_port:
        tcl_port = free_port()
    command = [str(emu), "-i", str(image), "-F", str(flash), "--no-diff",
               "--ram-size=64MB", "--enable-jtag", f"--remote-jtag-port={rbb_port}",
               "--max-cycles=1000000000"]
    environment = dict(os.environ, NOOP_HOME=str(XIANGSHAN),
                       XS_JTAG_RUN_WHILE_IDLE="1")
    metadata = {"status": "incomplete", "emu_command": command,
                "rbb_port": rbb_port, "tcl_port": tcl_port, "jtag_run_while_idle": True,
                "trace_metadata_logging": True,
                "openocd_mode": "examined_target" if examine_target else "direct_dmi_scans",
                "entry": hex(ENTRY), "exit_breakpoint": hex(EXIT),
                "emu_sha256": hashlib.sha256(emu.read_bytes()).hexdigest(),
                "image_sha256": hashlib.sha256(image.read_bytes()).hexdigest(),
                "openocd_sha256": hashlib.sha256(openocd.read_bytes()).hexdigest(),
                "flash_sha256": hashlib.sha256(flash.read_bytes()).hexdigest(),
                "control": "JTAG DTM -> DMI -> Debug Module SBA -> TileLink -> Trace registers"}
    write_json(directory / "capture.json", metadata)
    simulator = debugger = rpc = None

    try:
        with (directory / "emu.stdout.log").open("w") as stdout, \
                (directory / "emu.stderr.log").open("w") as stderr, \
                (directory / "openocd.log").open("w") as openocd_log:
            simulator = subprocess.Popen(command, cwd=directory, env=environment, stdout=stdout, stderr=stderr)
            # The simulator can buffer stderr. A fixed free port and the kernel's
            # listener table avoid waiting for an unflushed startup message.
            wait_for(lambda: listening(rbb_port), [simulator], 180, "remote_bitbang listener")
            environment.update(OT_RBB_PORT=str(rbb_port), OT_TCL_PORT=str(tcl_port))
            cfg = directory / "openocd-sba.cfg"
            if examine_target:
                shutil.copyfile(OPEN_TRACE / "src/test/resources/xiangshan/openocd-sba.cfg", cfg)
            else:
                cfg.write_text(openocd_config(rbb_port, tcl_port))
            debugger = subprocess.Popen([str(openocd), "-d3", "-f", str(directory / "openocd-sba.cfg")],
                                        cwd=directory, env=environment, stdout=openocd_log,
                                        stderr=subprocess.STDOUT)
            wait_for(lambda: listening(tcl_port), [simulator, debugger], 1800, "OpenOCD Tcl listener")
            rpc = RPC(tcl_port, timeout=1200, transcript=directory / "sba-rpc.jsonl")
            if examine_target:
                hart = bus = ExaminedTarget(rpc)
            else:
                dmi = DMI(rpc)
                hart = DebugHart(dmi)
                bus = SystemBus(dmi, directory / "sba-transactions.jsonl")
                metadata["dtmcs"] = hex(dmi.dtmcs)
                metadata["dmstatus"] = hex(dmi.read(DebugHart.DMSTATUS))

            read, write = bus.read, bus.write
            metadata["sbcs"] = hex(bus.sbcs)
            initial_pc, initial_dcsr = hart.read_pc_and_dcsr()
            metadata["initial_pc"] = hex(initial_pc)
            metadata["initial_dcsr"] = hex(initial_dcsr)
            if not 0x10000000 <= initial_pc < 0x10000018:
                raise RuntimeError("Hart did not halt in the flash hold program")
            if (initial_dcsr >> 6) & 7 != 3:
                raise RuntimeError("Hart did not halt due to the initial debug request")
            if initial_pc != 0x10000014:
                # Ensure the default KMHv3 mnstatus/mstatus setup has retired.
                hart.set_breakpoint(0x10000014)
                hart.resume(0x10000000)
                hart.wait_halted(300)
                if hart.read_pc_and_dcsr()[0] != 0x10000014:
                    raise RuntimeError("Flash initialization did not reach its hold loop")
                hart.clear_breakpoint()
            # Release component resets downstream first, discover and configure E-Trace.
            metadata["component_active"] = {}
            for name, address in (("atb", ATB), ("funnel", FUNNEL), ("encoder", ENCODER)):
                write(address, 1)
                value = read(address)
                metadata["component_active"][name] = hex(value)
                if not value & 1:
                    raise RuntimeError(f"Trace component did not activate: {address:#x}")
            if examine_target:
                capture_discovery(rpc, directory)
            else:
                words = [read(ENCODER + 0xE00 + 4 * index) for index in range(20)]
                discovery = directory / "discovery.bin"
                discovery.write_bytes(struct.pack("<20I", *words))
                write_json(directory / "discovery.json", read_snapshot(discovery))
            write(ENCODER + 0xF04, 1)
            write(ENCODER + 8, 0)
            features = read(ENCODER + 8)
            metadata["instruction_features"] = hex(features)
            if features & 0xFB:
                raise RuntimeError("Baseline instruction tracing features did not read back")
            if not probe_only:
                metadata["hardware_breakpoint"] = hart.set_breakpoint(EXIT)
            bridge_config = 1 | (ATB_ID << 8)
            write(ATB, bridge_config | 2)
            write(FUNNEL, 3)
            write(ENCODER, 0xF02007)
            metadata["encoder_enabled"] = hex(read(ENCODER))
            metadata["funnel_enabled"] = hex(read(FUNNEL))
            metadata["atb_enabled"] = hex(read(ATB))
            for name, mask, expected in (("encoder", 0xF02007, 0xF02007),
                                         ("funnel", 3, 3),
                                         ("atb", 0x7F03, bridge_config | 2)):
                if int(metadata[name + "_enabled"], 16) & mask != expected:
                    raise RuntimeError(f"{name} enable configuration did not read back")
            write_json(directory / "capture.json", metadata)

            print("Trace configured through SBA; resuming CoreMark", flush=True)
            resume_status = hart.resume(ENTRY)
            if resume_status is not None:
                metadata["dmstatus_resumed"] = hex(resume_status)
            if probe_only:
                def atb_seen():
                    with (directory / "emu.stderr.log").open("rb") as log:
                        log.seek(max(0, log.seek(0, os.SEEK_END) - 256 * 1024))
                        return b"[opentrace-atb]" in log.read()
                wait_for(atb_seen, [simulator, debugger], 300, "actual ATB output")
                metadata["status"] = "probe"
                print("SBA configuration and physical ATB output confirmed", flush=True)
                return
            halt_status = hart.wait_halted(7200)
            if halt_status is not None:
                metadata["dmstatus_breakpoint"] = hex(halt_status)

            final_pc, final_dcsr = hart.read_pc_and_dcsr()
            metadata["final_pc"] = hex(final_pc)
            metadata["final_a0"] = hart.read_gpr(10)
            metadata["final_dcsr"] = hex(final_dcsr)
            if int(metadata["final_pc"], 16) != EXIT or metadata["final_a0"] != 0:
                raise RuntimeError("CoreMark did not reach its success exit")
            if (int(metadata["final_dcsr"], 16) >> 6) & 7 != 2:
                raise RuntimeError("CoreMark did not stop due to the hardware breakpoint")

            for name, address, disabled in (("encoder", ENCODER, 0xF00001),
                                            ("funnel", FUNNEL, 1), ("atb", ATB, bridge_config)):
                write(address, disabled)
                for _ in range(30):
                    value = read(address)
                    if value & 11 == 9:
                        metadata[name + "_drained"] = hex(value)
                        break
                else:
                    raise RuntimeError(f"{name} did not become disabled and empty")
            for name, offset in (("dropped", 0xF10), ("loss_markers", 0xF18),
                                 ("stall_cycles", 0xF20), ("packets", 0xF38)):
                metadata[name] = read(ENCODER + offset)
            if metadata["dropped"] or metadata["loss_markers"]:
                raise RuntimeError("Encoder reported missing retirement")

            hart.clear_breakpoint()
            try:
                hart.resume()
            except (OSError, RuntimeError):
                # The good trap may terminate the emulator before the final JTAG response.
                pass
            simulator.wait(timeout=120)
            metadata["emu_exit_code"] = simulator.returncode
            if simulator.returncode != 0:
                raise RuntimeError("Emu did not exit successfully")
        if not any("HIT GOOD TRAP" in line for path in (directory / "emu.stdout.log",
                    directory / "emu.stderr.log") for line in path.open(errors="replace")):
            raise RuntimeError("Emu did not report HIT GOOD TRAP")
        uart = (directory / "emu.stdout.log").read_text(errors="replace")
        expected_crcs = {"seedcrc": 0xE9F5, "crclist": 0xE714, "crcmatrix": 0x1FD7,
                         "crcstate": 0x8E3A, "crcfinal": 0x72BE}
        metadata["coremark_crcs"] = {}
        for name, expected in expected_crcs.items():
            match = re.search(rf"{name}\s*:\s*0x([\da-fA-F]+)", uart)
            if not match or int(match[1], 16) != expected:
                raise RuntimeError(f"CoreMark {name} CRC did not match the reference")
            metadata["coremark_crcs"][name] = hex(expected)
        metadata["status"] = "captured"
    except BaseException as exc:
        metadata.update(status="failed", error=str(exc))
        raise
    finally:
        metadata["elapsed_seconds"] = time.monotonic() - started
        write_json(directory / "capture.json", metadata)
        if rpc is not None:
            rpc.close()
        stop(simulator)
        stop(debugger)


def compare_nemu(path, decoded, program):
    # TraceRTL's NEMU TraceInstruction layout is five uint64_t fields,
    # one uint32_t instruction and four uint8_t metadata fields (48 bytes).
    record = struct.Struct("<QQQQQIBBBB")
    raw = subprocess.check_output(["zstd", "-dc", str(path)])
    reference = []
    for pc, _, _, _, _, bits, _, _, _, exception in record.iter_unpack(raw):
        instruction = program.instruction(pc)
        mask = (1 << (8 * instruction.size)) - 1
        if exception or bits & mask != instruction.bits:
            raise ValueError(f"Independent NEMU trace is inconsistent with CoreMark at {pc:#x}")
        reference.append((pc, bits & mask, instruction.size))
    prefix = 0
    for expected, actual in zip(reference, decoded):
        if expected != actual:
            break
        prefix += 1
    suffix = 0
    for expected, actual in zip(reversed(reference[prefix:]), reversed(decoded[prefix:])):
        if expected != actual:
            break
        suffix += 1
    result = {
        "status": "passed" if reference == decoded else "different",
        "trace": str(path), "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
        "reference_instructions": len(reference), "decoded_instructions": len(decoded),
        "equal_prefix": prefix, "equal_suffix": suffix,
    }
    if prefix < min(len(reference), len(decoded)):
        result["first_mismatch"] = {
            "index": prefix, "nemu": reference[prefix], "decoded": decoded[prefix],
        }
    return result


def tail_types(instruction, next_pc):
    """Return E-Trace itype values consistent with the retired instruction."""
    if instruction.kind == "branch":
        fallthrough = instruction.pc + instruction.size
        if instruction.pc + instruction.immediate == fallthrough:
            return (4, 5)
        return (4,) if next_pc == fallthrough else (5,)
    if instruction.kind == "xret":
        return (3,)
    rd_link = instruction.rd in (1, 5)
    rs_link = instruction.rs1 in (1, 5)
    if instruction.kind == "direct":
        return (9,) if rd_link else (11,) if instruction.rd == 0 else (15,)
    if instruction.kind in ("indirect", "absolute"):
        if rd_link:
            return (12,) if rs_link and instruction.rd != instruction.rs1 else (8,)
        if rs_link:
            return (13,)
        return (10,) if instruction.rd == 0 else (14,)
    return (0,)


def check_trace_metadata(records, reference, program):
    """Check every group against retirement, even if no packet reports its PC."""
    if not records:
        return {"status": "unavailable", "records": 0}
    index = 0
    paired = 0
    mixed_size_pairs = 0
    result = {"status": "failed", "records": len(records)}

    def mismatch(group_index, reason):
        result["matched_instructions"] = index
        result["first_mismatch"] = readable({
            "group_index": group_index, "retirement_index": index,
            "reason": reason, "observed": records[group_index],
            "expected": reference[index] if index < len(reference) else None,
        })
        return result

    for group_index, group in enumerate(records):
        if index >= len(reference) or group["pc"] != reference[index][0]:
            return mismatch(group_index, "incorrect group start PC")
        if group.get("priv", 3) != 3 or group["iretire"] <= 0:
            return mismatch(group_index, "unexpected privilege or empty retirement group")
        remaining = group["iretire"]
        expected_pc = group["pc"]
        sizes = set()
        while remaining > 0:
            if index >= len(reference) or reference[index][0] != expected_pc:
                return mismatch(group_index, "discontinuity inside group")
            pc, _, size = reference[index]
            instruction = program.instruction(pc)
            sizes.add(size)
            remaining -= size // 2
            if remaining < 0:
                return mismatch(group_index, "iretire ends inside an instruction")
            if remaining and instruction.kind in ("branch", "direct", "indirect", "absolute", "xret", "break"):
                return mismatch(group_index, "control-flow instruction inside group")
            expected_pc = pc + size
            if not remaining:
                if group["ilastsize"] != int(size == 4):
                    return mismatch(group_index, "incorrect ilastsize")
                next_pc = reference[index + 1][0] if index + 1 < len(reference) else EXIT
                if group["itype"] not in tail_types(instruction, next_pc):
                    return mismatch(group_index, "incorrect itype")
            index += 1
        if group.get("slots") == 2:
            paired += 1
            mixed_size_pairs += len(sizes) == 2

    result.update(status="passed" if index == len(reference) else "failed",
                  matched_instructions=index, paired_entries=paired,
                  mixed_size_paired_entries=mixed_size_pairs)
    if index != len(reference):
        result["error"] = "Metadata stream ended before the final retirement"
    return result


def check(directory, image, nemu_reference=None):
    metadata = json.loads((directory / "capture.json").read_text())
    if metadata["status"] != "captured" or metadata["dropped"] or metadata["loss_markers"]:
        raise RuntimeError("Capture did not finish without loss")
    image_data = image.read_bytes()
    if hashlib.sha256(image_data).hexdigest() != metadata["image_sha256"]:
        raise RuntimeError("CoreMark image does not match the captured image hash")
    program = ProgramImage.from_raw(image_data, ENTRY)
    trace_bytes = bytearray()
    reference = []
    core_groups = []
    rob_entries = []
    previous_key = None
    beat_count = 0

    # Verilator routes Chisel printf to stdout. Include stderr for versions
    # configured to route RTL diagnostics there, preserving order within each file.
    with (directory / "atb-beats.jsonl").open("w") as atb_log, \
            (directory / "rob-slots.jsonl").open("w") as rob_log, \
            (directory / "core-groups.jsonl").open("w") as group_log:
        for name in ("emu.stdout.log", "emu.stderr.log"):
            with (directory / name).open(errors="replace") as log:
                for line in log:
                    match = ATB_BEAT.search(line)
                    if match:
                        identity, encoded_count = map(int, match.group(1, 2))
                        word = int(match.group(3), 16)
                        if identity != ATB_ID or not 0 <= encoded_count < 4 or word >= 1 << 32:
                            raise ValueError("Invalid actual ATB beat")
                        count = encoded_count + 1
                        trace_bytes.extend(word.to_bytes(4, "little")[:count])
                        atb_log.write(json.dumps({"beat": beat_count, "id": identity, "valid_bytes": count,
                                                 "data": hex(word)}) + "\n")
                        beat_count += 1
                    match = TRACE_GROUP.search(line)
                    if match:
                        hart, group, priv = map(int, match.group(1, 2, 3))
                        itype, iretire, ilastsize = map(int, match.group(5, 6, 7))
                        record = {"hart": hart, "group": group, "priv": priv, "pc": int(match[4], 16),
                                  "itype": itype, "iretire": iretire, "ilastsize": ilastsize}
                        group_log.write(json.dumps(readable(record)) + "\n")
                        if hart == 0 and priv != 4:
                            core_groups.append(record)
                    match = COMMIT.search(line)
                    if not match:
                        continue
                    hart, cycle, slot = map(int, match.group(1, 2, 3))
                    pc, count, raw = int(match[4], 16), int(match[5]), int(match[6], 16)
                    if hart or pc == EXIT or not ENTRY <= pc < ENTRY + len(image_data):
                        continue
                    key = cycle, slot
                    if previous_key is not None and key <= previous_key:
                        raise ValueError("ROB samples are not ordered by cycle and slot")
                    previous_key = key
                    rob_log.write(json.dumps({"cycle": cycle, "slot": slot, "pc": hex(pc),
                                              "count": count, "first_instruction": hex(raw)}) + "\n")
                    if not 1 <= count <= 8:
                        raise ValueError("Invalid retired instruction count")
                    entry_match = ENTRY_TRACE.search(line)
                    if entry_match:
                        itype, iretire, ilastsize = map(int, entry_match.groups())
                        entry = {"cycle": cycle, "entry": slot // 2, "pc": pc, "itype": itype,
                                 "iretire": iretire, "ilastsize": ilastsize, "slots": 1}
                        if rob_entries and (rob_entries[-1]["cycle"], rob_entries[-1]["entry"]) == (cycle, slot // 2):
                            previous = rob_entries[-1]
                            if any(entry[field] != previous[field] for field in ("itype", "iretire", "ilastsize")):
                                raise ValueError("ROB slots disagree on the entry Trace metadata")
                            previous["slots"] += 1
                        else:
                            rob_entries.append(entry)
                    for i in range(count):
                        insn = program.instruction(pc)
                        # XiangShan's frontend expands RVC before Decode/Rename.
                        # For native instructions, the ROB's word is directly checkable.
                        if i == 0 and insn.size == 4 and raw != insn.bits:
                            raise ValueError(f"ROB instruction disagrees with the image at {pc:#x}")
                        reference.append((pc, insn.bits, insn.size))
                        pc += insn.size

    if not trace_bytes or not reference:
        raise ValueError("Missing physical ATB transfers or independent retirement records")
    with (directory / "rob-entries.jsonl").open("w") as entry_log:
        for entry in rob_entries:
            entry_log.write(json.dumps(readable(entry)) + "\n")
    metadata_results = {"rob_entry_metadata": check_trace_metadata(rob_entries, reference, program),
                        "encoder_ingress_metadata": check_trace_metadata(core_groups, reference, program)}
    write_json(directory / "comparison.json", {"status": "incomplete", **metadata_results})
    (directory / "trace.bin").write_bytes(trace_bytes)
    with (directory / "retired-instructions.tsv").open("w") as expected:
        expected.write("index\tpc\tinstruction\tsize\n")
        for index, (pc, bits, size) in enumerate(reference):
            expected.write(f"{index}\t{pc:#x}\t{bits:#x}\t{size}\n")
    write_json(directory / "trace.json", {
        "discovery": "discovery.bin",
        "sources": {"0": {"hart_id": 0, "raw": image.name, "base": hex(ENTRY), "xlen": 64}},
    })
    decoder = load_config(directory / "trace.json")
    decoded = []
    end_packets = 0
    trace_loss_packets = 0
    architectural_traps = 0
    with (directory / "decoded-events.jsonl").open("w") as events, \
            (directory / "decoded-instructions.tsv").open("w") as actual:
        actual.write("index\tpc\tinstruction\tsize\n")
        for offset in range(0, len(trace_bytes), 4096):
            for event in decoder.feed(trace_bytes[offset:offset + 4096]):
                events.write(json.dumps(readable(event)) + "\n")
                if event["kind"] == "instruction":
                    pc, bits, size = event["pc"], event["instruction"], event["size"]
                    actual.write(f"{len(decoded)}\t{pc:#x}\t{bits:#x}\t{size}\n")
                    decoded.append((pc, bits, size))
                elif event["kind"] == "support":
                    if event["qual_status"] in (1, 3):
                        end_packets += 1
                    elif event["qual_status"] == 2:
                        trace_loss_packets += 1
                elif event["kind"] == "trap":
                    architectural_traps += 1
        decoder.finish()

    comparison = {
        "status": "passed" if reference == decoded and end_packets and not trace_loss_packets and not architectural_traps else "failed",
        "atb_beats": beat_count, "trace_bytes": len(trace_bytes),
        "retired_instructions": len(reference), "decoded_instructions": len(decoded),
        "trace_end_packets": end_packets, "trace_loss_packets": trace_loss_packets,
        "architectural_traps": architectural_traps,
        "first_reference_pc": hex(reference[0][0]), "first_decoded_pc": hex(decoded[0][0]) if decoded else None,
        "bits_per_instruction": len(trace_bytes) * 8 / len(reference),
        "dropped": metadata["dropped"], "loss_markers": metadata["loss_markers"],
        "comparison": "all ordered (PC, raw instruction, size) tuples, including repeats",
        **metadata_results,
    }
    for index, (expected, actual) in enumerate(zip(reference, decoded)):
        if expected != actual:
            comparison["first_mismatch"] = {"index": index, "expected": expected, "actual": actual}
            break
    if reference[0][0] != ENTRY:
        comparison["status"] = "failed"
    for result in metadata_results.values():
        if result["status"] == "failed" or (metadata.get("trace_metadata_logging") and result["status"] != "passed"):
            comparison["status"] = "failed"
    if nemu_reference is not None:
        comparison["nemu_reference"] = compare_nemu(nemu_reference, decoded, program)
    write_json(directory / "comparison.json", comparison)
    print(json.dumps(comparison, indent=2), flush=True)
    if comparison["status"] != "passed":
        raise RuntimeError("Decoded instruction trace does not match architectural retirement")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--emu", type=Path, default=XIANGSHAN / "build/emu")
    parser.add_argument("--image", type=Path,
                        default=XIANGSHAN / "ready-to-run/coremark-2-iteration.bin")
    parser.add_argument("--openocd", type=Path, default=DEFAULT_OPENOCD)
    parser.add_argument("--nemu-reference", type=Path, help="Optional independent NEMU TraceRTL .trace.zstd")
    parser.add_argument("--check-only", action="store_true")
    parser.add_argument("--probe-only", action="store_true", help="Rehearse SBA and wait for initial ATB output")
    parser.add_argument("--examine-target", action="store_true", help="Use OpenOCD RISC-V target examination and breakpoint commands")
    args = parser.parse_args()
    directory = args.output.resolve()
    image = directory / "coremark.bin"
    if not args.check_only:
        directory.mkdir(parents=True)
        with (directory / "environment.log").open("w") as output:
            print(platform.node(), time.strftime("%Y-%m-%d %H:%M:%S %z"), file=output, flush=True)
            for command in (["uptime"], ["lscpu"], ["free", "-h"], ["mpstat", "1", "3"],
                            [str(args.openocd.resolve()), "--version"]):
                subprocess.run(command, stdout=output, stderr=subprocess.STDOUT, check=True)
        shutil.copyfile(args.image.resolve(), image)
        collect(directory, args.emu.resolve(), image, args.openocd.resolve(), args.probe_only, args.examine_target)
        if args.probe_only:
            return
    result = directory / "comparison.json"
    write_json(result, {"status": "incomplete"})
    try:
        check(directory, image, args.nemu_reference.resolve() if args.nemu_reference else None)
    except BaseException as exc:
        existing = json.loads(result.read_text())
        existing.update(status="failed", error=str(exc))
        write_json(result, existing)
        raise


if __name__ == "__main__":
    main()
