"""Minimal RV64 Debug Module access through OpenOCD's physical JTAG scans.

The simulator is slow enough that generic OpenOCD target examination and
trigger enumeration can dominate capture time. This driver accesses the known
single-hart Debug Module using DTMCS, DMI, abstract commands, and SBA.
"""

from contextlib import contextmanager
import json
from pathlib import Path
import time


def openocd_config(rbb_port, tcl_port):
    return f"""adapter driver remote_bitbang
remote_bitbang host 127.0.0.1
remote_bitbang port {rbb_port}
transport select jtag
reset_config none
jtag newtap xs cpu -irlen 5 -expected-id 0x1
bindto 127.0.0.1
gdb port disabled
tcl port {tcl_port}
telnet port disabled
init
"""


class DMI:
    def __init__(self, rpc):
        self.rpc = rpc
        self.dtmcs = int(rpc.run("irscan xs.cpu 0x10; drscan xs.cpu 32 0"), 16)
        if (self.dtmcs & 0xF) != 1 or (self.dtmcs >> 10) & 3:
            raise RuntimeError(f"Unsupported or busy DTMCS: {self.dtmcs:#x}")
        self.address_bits = (self.dtmcs >> 4) & 0x3F
        if not 7 <= self.address_bits <= 30:
            raise RuntimeError(f"Unexpected DMI address width: {self.address_bits}")
        self.scan_bits = self.address_bits + 34
        self.idle = max((self.dtmcs >> 12) & 7, 8)
        rpc.run("irscan xs.cpu 0x11")

    def batch(self, *requests):
        # Capture the previous response while shifting the next request. An
        # explicit NOP clocks out the final response. A failed scan is fatal
        # because replaying a possibly completed SBA write is unsafe.
        commands = ["set results {}"]
        for op, address, value in requests:
            if not 0 <= address < 1 << self.address_bits or not 0 <= value < 1 << 32:
                raise ValueError("DMI request field out of range")
            request = (address << 34) | (value << 2) | op
            commands.extend((f"lappend results [drscan xs.cpu {self.scan_bits} {request:#x}]",
                             f"runtest {self.idle}"))
        commands.append(f"lappend results [drscan xs.cpu {self.scan_bits} 0]")
        commands.append('join $results " "')
        responses = [int(word, 16) for word in self.rpc.run("; ".join(commands)).split()]
        if len(responses) != len(requests) + 1 or responses[0] & 3:
            raise RuntimeError("Missing or failed DMI response")
        data = []
        for (op, address, _), response in zip(requests, responses[1:]):
            if response & 3:
                raise RuntimeError(f"DMI status {response & 3} during access to {address:#x}")
            if op == 1 and response >> 34 != address:
                raise RuntimeError(f"DMI response address mismatch for {address:#x}")
            data.append((response >> 2) & 0xFFFFFFFF)
        return data

    def read(self, address):
        return self.batch((1, address, 0))[0]

    def write(self, address, value):
        self.batch((2, address, value))


class SystemBus:
    SBCS = 0x38
    ADDRESS0 = 0x39
    ADDRESS1 = 0x3A
    DATA0 = 0x3C
    ACCESS32 = 2 << 17
    READ_ON_ADDRESS = 1 << 20
    BUSY = 1 << 21
    ERRORS = (1 << 22) | (7 << 12)

    def __init__(self, dmi, transcript):
        self.dmi = dmi
        self.transcript = Path(transcript)
        self.sbcs = self.dmi.read(self.SBCS)
        self.check_access32()
        self.wait(self.sbcs)
        self.dmi.batch((2, self.SBCS, self.ACCESS32), (2, self.ADDRESS1, 0))
        self.read_mode = False

    def check_access32(self):
        if not self.sbcs & 4:
            raise RuntimeError(f"Debug Module lacks 32-bit SBA access: {self.sbcs:#x}")

    def wait(self, status):
        for _ in range(30):
            if status & self.ERRORS:
                raise RuntimeError(f"SBA operation failed: SBCS={status:#x}")
            if not status & self.BUSY:
                return status
            status = self.dmi.read(self.SBCS)
        raise TimeoutError(f"SBA remained busy: SBCS={status:#x}")

    def record(self, operation, address, value, status):
        item = {"operation": operation, "address": hex(address), "value": hex(value), "sbcs": hex(status)}
        with self.transcript.open("a") as output:
            output.write(json.dumps(item) + "\n")
        print(f"SBA {operation.upper():5s} {address:#010x} = {value:#010x}", flush=True)

    def set_mode(self, read):
        if read != self.read_mode:
            self.dmi.write(self.SBCS, self.ACCESS32 | (self.READ_ON_ADDRESS if read else 0))
            self.read_mode = read

    def write(self, address, value):
        self.set_mode(False)
        status = self.dmi.batch((2, self.ADDRESS0, address), (2, self.DATA0, value), (1, self.SBCS, 0))[-1]
        self.record("write", address, value, self.wait(status))

    def read(self, address):
        self.set_mode(True)
        status = self.dmi.batch((2, self.ADDRESS0, address), (1, self.SBCS, 0))[-1]
        status = self.wait(status)
        value = self.dmi.read(self.DATA0)
        self.record("read", address, value, status)
        return value


class DebugHart:
    DMCONTROL = 0x10
    DMSTATUS = 0x11
    ABSTRACTCS = 0x16
    COMMAND = 0x17
    DATA0 = 4
    DATA1 = 5
    PROGBUF0 = 0x20
    PROGBUF1 = 0x21
    ALL_HALTED = 1 << 9
    ALL_RESUME_ACK = 1 << 17
    CSR_DCSR = 0x7B0
    CSR_DPC = 0x7B1
    CSR_TSELECT = 0x7A0
    CSR_TDATA1 = 0x7A1
    CSR_TDATA2 = 0x7A2
    CSR_TINFO = 0x7A4
    SCRATCH_GPR = 8

    def __init__(self, dmi):
        self.dmi = dmi
        self.dmi.write(self.DMCONTROL, 1)
        self.dmstatus = self.dmi.read(self.DMSTATUS)
        if not self.dmstatus & (1 << 7) or (self.dmstatus & 0xF) != 2:
            raise RuntimeError(f"Unexpected or unauthenticated Debug Module: {self.dmstatus:#x}")
        self.halt()
        abstractcs = self.dmi.read(self.ABSTRACTCS)
        if (abstractcs & 0xF) < 2 or ((abstractcs >> 24) & 0x1F) < 2:
            raise RuntimeError(f"Insufficient Debug Program Buffer/data registers: {abstractcs:#x}")
        self.dmi.write(self.PROGBUF1, 0x00100073)  # EBREAK ends program buffer execution.
        self.breakpoint = None

    def wait_status(self, mask, timeout):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            status = self.dmi.read(self.DMSTATUS)
            if status & mask:
                return status
            time.sleep(0.2)
        raise TimeoutError(f"DMSTATUS did not assert {mask:#x}")

    def halt(self):
        self.dmi.write(self.DMCONTROL, 0x80000001)
        status = self.wait_status(self.ALL_HALTED, 300)
        self.dmi.write(self.DMCONTROL, 1)
        return status

    def wait_halted(self, timeout):
        return self.wait_status(self.ALL_HALTED, timeout)

    def resume(self, pc=None):
        if pc is not None:
            with self.csr_access() as csr:
                csr.write(self.CSR_DPC, pc)
        self.dmi.write(self.DMCONTROL, 0x40000001)
        status = self.wait_status(self.ALL_RESUME_ACK, 300)
        self.dmi.write(self.DMCONTROL, 1)
        return status

    def abstract(self, command, *setup):
        status = self.dmi.batch(*setup, (2, self.COMMAND, command), (1, self.ABSTRACTCS, 0))[-1]
        for _ in range(40):
            if not status & (1 << 12):
                if status & 0x700:
                    raise RuntimeError(f"Abstract command {command:#x} failed: abstractcs={status:#x}")
                return
            status = self.dmi.read(self.ABSTRACTCS)
        raise TimeoutError(f"Abstract command remained busy: {command:#x}")

    def read_gpr(self, index):
        self.abstract(0x00321000 | index)
        low, high = self.dmi.batch((1, self.DATA0, 0), (1, self.DATA1, 0))
        return low | (high << 32)

    def write_gpr(self, index, value):
        self.abstract(0x00331000 | index, (2, self.DATA0, value & 0xFFFFFFFF),
                      (2, self.DATA1, value >> 32))

    def run_instruction(self, word):
        self.abstract(0x00241000, (2, self.PROGBUF0, word))

    @contextmanager
    def csr_access(self):
        saved = self.read_gpr(self.SCRATCH_GPR)
        try:
            yield CSRAccess(self)
        finally:
            self.write_gpr(self.SCRATCH_GPR, saved)

    def read_pc_and_dcsr(self):
        with self.csr_access() as csr:
            return csr.read(self.CSR_DPC), csr.read(self.CSR_DCSR)

    def set_breakpoint(self, address):
        with self.csr_access() as csr:
            tselect = csr.read(self.CSR_TSELECT)
            csr.write(self.CSR_TSELECT, 0)
            info = csr.read(self.CSR_TINFO)
            control = csr.read(self.CSR_TDATA1)
            old_address = csr.read(self.CSR_TDATA2)
            if not info & (1 << 6) or control >> 60 != 15:
                raise RuntimeError(f"Trigger 0 is unavailable for mcontrol6: tinfo={info:#x}, tdata1={control:#x}")
            # Type 6, dmode, action=enter Debug Mode, M-mode, execute, match=equal.
            config = (6 << 60) | (1 << 59) | (1 << 12) | (1 << 6) | (1 << 2)
            csr.write(self.CSR_TDATA2, address)
            csr.write(self.CSR_TDATA1, config)
            actual_control = csr.read(self.CSR_TDATA1)
            actual_address = csr.read(self.CSR_TDATA2)
            if actual_control != config or actual_address != address:
                raise RuntimeError(f"Hardware trigger did not read back: tdata1={actual_control:#x}, tdata2={actual_address:#x}")
            self.breakpoint = (tselect, control, old_address)
            return {"slot": 0, "tinfo": hex(info), "tdata1": hex(actual_control), "tdata2": hex(actual_address)}

    def clear_breakpoint(self):
        if self.breakpoint is None:
            raise RuntimeError("No hardware breakpoint was set")
        tselect, control, address = self.breakpoint
        with self.csr_access() as csr:
            csr.write(self.CSR_TSELECT, 0)
            csr.write(self.CSR_TDATA1, control)
            csr.write(self.CSR_TDATA2, address)
            if csr.read(self.CSR_TDATA1) != control:
                raise RuntimeError("Hardware breakpoint did not clear")
            csr.write(self.CSR_TSELECT, tselect)
        self.breakpoint = None


class CSRAccess:
    """CSR accesses via a scratch GPR with abstract program-buffer execution."""

    def __init__(self, hart):
        self.hart = hart

    def read(self, address):
        # CSRRS scratch, csr, x0
        instruction = (address << 20) | (2 << 12) | (self.hart.SCRATCH_GPR << 7) | 0x73
        self.hart.run_instruction(instruction)
        return self.hart.read_gpr(self.hart.SCRATCH_GPR)

    def write(self, address, value):
        self.hart.write_gpr(self.hart.SCRATCH_GPR, value)
        # CSRRW x0, csr, scratch
        instruction = (address << 20) | (self.hart.SCRATCH_GPR << 15) | (1 << 12) | 0x73
        self.hart.run_instruction(instruction)
