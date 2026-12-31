#***************************************************************************************
# Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
# Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
# Copyright (c) 2020-2021 Peng Cheng Laboratory
#
# XiangShan is licensed under Mulan PSL v2.
# You can use this software according to the terms and conditions of the Mulan PSL v2.
# You may obtain a copy of Mulan PSL v2 at:
#          http://license.coscl.org.cn/MulanPSL2
#
# THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
# EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
# MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
#
# See the Mulan PSL v2 for more details.
#***************************************************************************************

# Simple version of xiangshan python wrapper

import argparse
import glob
import json
import os
import random
import signal
import subprocess
import sys
import time
import shlex
import psutil
import pathlib
from collections import Counter
from typing import Tuple, Set

TIMEOUT_EXIT_CODE = 124
INTERRUPT_EXIT_CODE = 128 + signal.SIGINT
PROCESS_GROUP_GRACE_SECONDS = 5


def terminate_process_group(proc, process_group, grace_seconds=None):
    """Stop *process_group* and reap *proc*, even after repeated interrupts.

    SIGINT gives the emulator a chance to run its existing signal cleanup.
    SIGKILL is still sent after the grace period (or after the group leader
    exits) because a shell's background descendants may ignore SIGINT and
    outlive their leader.
    """
    if grace_seconds is None:
        grace_seconds = PROCESS_GROUP_GRACE_SECONDS
    try:
        try:
            os.killpg(process_group, signal.SIGINT)
        except ProcessLookupError:
            pass

        try:
            proc.wait(timeout=grace_seconds)
        except (subprocess.TimeoutExpired, KeyboardInterrupt):
            pass
    finally:
        # Keep both operations in one retry loop so another Ctrl-C cannot land
        # in an unprotected gap between escalation and reaping.
        kill_sent = False
        reaped = False
        while not reaped:
            try:
                if not kill_sent:
                    try:
                        os.killpg(process_group, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                    kill_sent = True
                proc.wait()
                reaped = True
            except KeyboardInterrupt:
                continue


def find_files_with_suffix(root_dir, suffixes):
    matching_files = []
    for dirpath, _, filenames in os.walk(root_dir):
        for filename in filenames:
            if any(filename.endswith(suffix) for suffix in suffixes):
                absolute_path = os.path.join(dirpath, filename)
                matching_files.append(absolute_path)
    return matching_files

def load_all_gcpt(gcpt_paths):
    all_gcpt = []
    for gcpt_path in gcpt_paths:
        all_gcpt.extend(find_files_with_suffix(gcpt_path, ['.zstd', '.gz']))
    return all_gcpt

def pgo_thread_shortfall(emulator, pgo, threads, available=None):
    '''return the number of CPUs this process can use if a Verilator PGO build with `threads` emu threads
    cannot train on them, otherwise None'''
    if emulator != "verilator" or not pgo or not threads or threads <= 1:
        return None
    if available is None:
        if hasattr(os, "sched_getaffinity"):
            available = len(os.sched_getaffinity(0))
        else:
            available = os.cpu_count() or threads
    return available if available < threads else None

class XSArgs(object):
    script_path = os.path.realpath(__file__)
    # default path to the repositories
    noop_home = os.path.join(os.path.dirname(script_path), "..")
    nemu_home = os.path.join(noop_home, "../NEMU")
    am_home = os.path.join(noop_home, "../nexus-am")
    dramsim3_home = os.path.join(noop_home, "../DRAMsim3")
    default_wave_home = os.path.join(noop_home, "build")
    wave_home   = default_wave_home

    def __init__(self, args):
        # all path environment variables that should be set
        all_path = [
            # (python argument, environment variable, default, target function)
            (None, "NOOP_HOME", self.noop_home, self.set_noop_home),
            (args.nemu, "NEMU_HOME", self.nemu_home, self.set_nemu_home),
            (args.am, "AM_HOME", self.am_home, self.set_am_home),
            (args.dramsim3, "DRAMSIM3_HOME", self.dramsim3_home, self.set_dramsim3_home),
        ]
        for (arg_in, env, default, set_func) in all_path:
            set_func(self.__extract_path(arg_in, env, default))
        # Chisel arguments
        self.enable_log = args.enable_log
        self.num_cores = args.num_cores
        # Makefile arguments
        self.threads = args.threads
        self.make_threads = args.make_threads
        self.with_constantin = 1 if args.with_constantin else None
        self.with_dramsim3 = 1 if args.with_dramsim3 else None
        self.is_release = 1 if args.release else None
        self.is_spike = "Spike" if args.spike else None
        self.trace = 1 if args.trace or not args.disable_fork and not args.trace_fst else None
        self.trace_fst = "fst" if args.trace_fst else None
        self.simfrontend = 1 if args.simfrontend else None
        self.tracertl = args.tracertl
        self.config = args.config
        self.yaml_config = args.yaml_config
        self.emu_optimize = args.emu_optimize
        self.xprop = 1 if args.xprop else None
        self.issue = args.issue
        self.llc = args.llc
        self.with_chiseldb = 1 if args.enable_db or args.enable_rolling else 0
        self.with_rollingdb = 1 if args.enable_rolling else None
        # emu arguments
        self.max_instr = args.max_instr
        self.ram_size = args.ram_size
        self.seed = args.seed if args.seed is not None else random.randint(0, 9999)
        self.numa = args.numa
        self.numa_max_retry = args.numa_max_retry
        self.diff = args.diff
        if args.spike and "nemu" in args.diff:
            self.diff = self.diff.replace("nemu-interpreter", "spike")
        self.fork = not args.disable_fork
        self.disable_diff = args.no_diff
        self.dump_db = args.enable_db or args.enable_rolling
        self.db_path = args.db_path
        self.gcpt_restore_bin = args.gcpt_restore_bin
        self.instr_trace = args.instr_trace
        self.pgo = args.pgo
        self.pgo_max_cycle = args.pgo_max_cycle
        self.pgo_emu_args = args.pgo_emu_args
        self.llvm_profdata = args.llvm_profdata
        self.emulator = args.emulator
        self.emu_trace_all = 1 if args.trace_all else None
        self.flash = args.flash
        # wave dump path
        if args.wave_dump is not None:
            self.set_wave_home(args.wave_dump)
        else:
            self.set_wave_home(self.default_wave_home)

    def get_env_variables(self):
        all_env = {
            "NOOP_HOME"    : self.noop_home,
            "NEMU_HOME"    : self.nemu_home,
            "WAVE_HOME"    : self.wave_home,
            "AM_HOME"      : self.am_home,
            "DRAMSIM3_HOME": self.dramsim3_home,
            "MODULEPATH": "/usr/share/Modules/modulefiles:/etc/modulefiles"
        }
        return all_env

    def get_chisel_args(self, prefix=None):
        chisel_args = [
            (self.enable_log, "enable-log")
        ]
        args = map(lambda x: x[1], filter(lambda arg: arg[0], chisel_args))
        if prefix is not None:
            args = map(lambda x: prefix + x, args)
        return args

    def get_makefile_args(self):
        makefile_args = [
            (self.threads,       "EMU_THREADS"),
            (self.with_dramsim3, "WITH_DRAMSIM3"),
            (self.with_constantin, "WITH_CONSTANTIN"),
            (self.is_release,    "RELEASE"),
            (self.is_spike,      "REF"),
            (self.trace,         "EMU_TRACE"),
            (self.trace_fst,     "EMU_TRACE"),
            (self.config,        "CONFIG"),
            (self.num_cores,     "NUM_CORES"),
            (self.emu_optimize,  "EMU_OPTIMIZE"),
            (self.xprop,         "ENABLE_XPROP"),
            (self.with_chiseldb, "WITH_CHISELDB"),
            (self.with_rollingdb, "WITH_ROLLINGDB"),
            (self.yaml_config,   "YAML_CONFIG"),
            (self.pgo,           "PGO_WORKLOAD"),
            (self.pgo_max_cycle, "PGO_MAX_CYCLE"),
            (self.pgo_emu_args,  "PGO_EMU_ARGS"),
            (self.llvm_profdata, "LLVM_PROFDATA"),
            (self.issue,         "ISSUE"),
            (self.llc,           "LLC"),
            (self.simfrontend,   "ENABLE_SIMFRONTEND"),
            (self.emu_trace_all, "EMU_TRACE_ALL"),
        ]
        args = filter(lambda arg: arg[0] is not None, makefile_args)
        args = [(shlex.quote(str(arg[0])), arg[1]) for arg in args] # shell escape
        return args

    def get_emu_args(self):
        emu_args = [
            (self.max_instr, "max-instr"),
            (self.diff,      "diff"),
            (self.seed,      "seed"),
            (self.ram_size,  "ram-size"),
            (self.db_path,   "db-path"),
        ]
        args = filter(lambda arg: arg[0] is not None, emu_args)
        return args

    def show(self):
        print("Extra environment variables:")
        env = self.get_env_variables()
        for env_name in env:
            print(f"{env_name}: {env[env_name]}")
        print()
        print("Chisel arguments:")
        print(" ".join(self.get_chisel_args()))
        print()
        print("Makefile arguments:")
        for val, name in self.get_makefile_args():
            print(f"{name}={val}")
        print()
        print("emu arguments:")
        for val, name in self.get_emu_args():
            print(f"--{name} {val}")
        print()

    def __extract_path(self, path, env=None, default=None):
        if path is None and env is not None:
            path = os.getenv(env)
        if path is None and default is not None:
            path = default
        path = os.path.realpath(path)
        return path

    def set_noop_home(self, path):
        self.noop_home = path

    def set_nemu_home(self, path):
        self.nemu_home = path

    def set_am_home(self, path):
        self.am_home = path

    def set_dramsim3_home(self, path):
        self.dramsim3_home = path

    def set_wave_home(self, path):
        print(f"set wave home to {path}")
        self.wave_home = path

# XiangShan environment
class XiangShan(object):
    def __init__(self, args):
        self.args = XSArgs(args)
        self.timeout = args.timeout
        self.numa_info = None
        self.isa_smoke_runlist = args.isa_smoke_runlist
        self.isa_smoke_extension = args.isa_smoke_extension

    def show(self):
        self.args.show()

    def make_clean(self):
        print("Clean up CI workspace")
        self.show()
        return_code = self.__exec_cmd(f'make -C $NOOP_HOME clean')
        return return_code

    def generate_verilog(self):
        print("Generating XiangShan verilog with the following configurations:")
        self.show()
        sim_args = " ".join(self.args.get_chisel_args(prefix="--"))
        make_args = " ".join(map(lambda arg: f"{arg[1]}={arg[0]}", self.args.get_makefile_args()))
        return_code = self.__exec_cmd(f'make -C $NOOP_HOME verilog SIM_ARGS="{sim_args}" {make_args}')
        return return_code

    def generate_sim_verilog(self):
        print("Generating XiangShan sim-verilog with the following configurations:")
        self.show()
        sim_args = " ".join(self.args.get_chisel_args(prefix="--"))
        make_args = " ".join(map(lambda arg: f"{arg[1]}={arg[0]}", self.args.get_makefile_args()))
        return_code = self.__exec_cmd(f'make -C $NOOP_HOME sim-verilog SIM_ARGS="{sim_args}" {make_args}')
        return return_code

    def build_emu(self):
        print("Building XiangShan emu with the following configurations:")
        self.show()
        shortfall = pgo_thread_shortfall(self.args.emulator, self.args.pgo, self.args.threads)
        if shortfall is not None:
            print(f"Error: PGO training would abort: only {shortfall} CPUs are available but the emu is built with "
                  f"--threads {self.args.threads} (Verilator refuses to run a model built with more threads "
                  f"than CPUs, and the build would continue with an almost empty profile).", file=sys.stderr)
            print(f"Run on at least {self.args.threads} CPUs, lower --threads, or drop --pgo.", file=sys.stderr)
            return 1
        sim_args = " ".join(self.args.get_chisel_args(prefix="--"))
        make_args = " ".join(map(lambda arg: f"{arg[1]}={arg[0]}", self.args.get_makefile_args()))
        threads = self.args.make_threads
        if self.args.tracertl:
            # TraceRTL: the same exec build options, plus --trace-rtl (see TraceRTL/xiangshan.mk)
            return_code = self.__exec_cmd(f'make -C $NOOP_HOME emu-tracertl -j{threads} SIM={self.args.emulator} SIM_ARGS="{sim_args}" {make_args}')
        elif self.args.emulator == "verilator":
            return_code = self.__exec_cmd(f'make -C $NOOP_HOME emu -j{threads} SIM_ARGS="{sim_args}" {make_args}')
        elif self.args.emulator == "gsim":
            return_code = self.__exec_cmd(f'make -C $NOOP_HOME gsim GSIM=1 -j{threads} SIM_ARGS="{sim_args}" {make_args}')
        elif self.args.emulator == "grhsim":
            return_code = self.__exec_cmd(f'make -C $NOOP_HOME emu GRHSIM=1 CHISEL_TARGET=chirrtl GRHSIM_FIRRTL_LAYERS=Verification.Assert -j{threads} SIM_ARGS="{sim_args}" {make_args}')
        else:
            raise ValueError(f"Unsupported emulator: {self.args.emulator}")
        return return_code

    def build_simv(self):
        print("Building XiangShan simv with the following configurations")
        self.show()
        make_args = " ".join(map(lambda arg: f"{arg[1]}={arg[0]}", self.args.get_makefile_args()))
        # TODO: make the following commands grouped as unseen scripts
        return_code = self.__exec_cmd(f'\
            eval `/usr/bin/modulecmd zsh load license`;\
            eval `/usr/bin/modulecmd zsh load synopsys/vcs/Q-2020.03-SP2`;\
            eval `/usr/bin/modulecmd zsh load synopsys/verdi/S-2021.09-SP1`;\
            VERDI_HOME=/nfs/tools/synopsys/verdi/S-2021.09-SP1 \
            make -C $NOOP_HOME simv {make_args} CONSIDER_FSDB=1')  # set CONSIDER_FSDB for compatibility
        return return_code

    def run_emu(self, workload):
        print("Running XiangShan emu with the following configurations:")
        self.show()
        emu_args = " ".join(map(lambda arg: f"--{arg[1]} {shlex.quote(str(arg[0]))}", self.args.get_emu_args()))
        print("workload:", workload)
        instr_trace = self.__get_ci_workloads_instr_trace(self.args.instr_trace)
        instr_trace_valid = len(instr_trace) != 0
        if instr_trace_valid:
            print("workload instr trace: ", instr_trace)
        numa_args = ""
        if self.args.numa:
            if self.numa_info is None:
                self.numa_info = get_free_cores(self.args.threads, self.args.numa_max_retry)
            numa_args = f"numactl -m {self.numa_info[0]} -C {self.numa_info[1]}-{self.numa_info[2]}"
        fork_args = "--enable-fork" if self.args.fork else ""
        # TraceRTL replays a trace instead of an image and checks every commit against it
        workload_args = f"--tracertl-file {shlex.quote(workload)}" if self.args.tracertl else f"-i {shlex.quote(workload)}"
        diff_args = "--no-diff" if self.args.disable_diff or self.args.tracertl else ""
        chiseldb_args = "--dump-db" if self.args.dump_db else ""
        instr_trace_args = f"--instr-trace {instr_trace}" if instr_trace_valid else ""
        gcpt_restore_args = f"-r {self.args.gcpt_restore_bin}" if len(self.args.gcpt_restore_bin) != 0 else ""
        flash_args = f"--flash {self.args.flash}" if self.args.flash is not None else ""
        return_code = self.__exec_cmd(f'ulimit -s {32 * 1024}; {numa_args} $NOOP_HOME/build/emu {workload_args} {emu_args} {fork_args} {diff_args} {chiseldb_args} {gcpt_restore_args} {instr_trace_args} {flash_args}')
        return return_code

    def run_simv(self, workload):
        print("Running XiangShan simv with the following configurations:")
        self.show()
        diff_args = "$NOOP_HOME/"+ args.diff
        assert_args = "-assert finish_maxfail=30 -assert global_finish_maxfail=10000"
        return_code = self.__exec_cmd(f'cd $NOOP_HOME/build && ./simv +workload={workload} +diff={diff_args} +dump-wave=fsdb {assert_args} | tee simv.log')
        if return_code != 0:
            return return_code
        with open(f"{self.args.noop_home}/build/simv.log") as f:
            content = f.read()
            if "Offending" in content or "HIT GOOD TRAP" not in content:
                return 1
        return return_code

    def run(self, args):
        if args.ci is not None:
            return self.run_ci(args.ci)
        if args.ci_vcs is not None:
            return self.run_ci_vcs(args.ci_vcs)
        actions = [
            (args.generate, lambda _ : self.generate_verilog()),
            (args.vcs_gen, lambda _ : self.generate_sim_verilog()),
            (args.build, lambda _ : self.build_emu()),
            (args.vcs_build, lambda _ : self.build_simv()),
            (args.workload, lambda args: self.run_emu(args.workload)),
            (args.clean, lambda _ : self.make_clean())
        ]
        valid_actions = map(lambda act: act[1], filter(lambda act: act[0], actions))
        for i, action in enumerate(valid_actions):
            print(f"Action {i}:")
            ret = action(args)
            if ret:
                return ret
        return 0

    def __exec_cmd(self, cmd):
        env = dict(os.environ)
        env.update(self.args.get_env_variables())
        print("subprocess call cmd:", cmd)
        start = time.time()
        proc = subprocess.Popen(cmd, shell=True, env=env, start_new_session=True)
        process_group = proc.pid
        try:
            return_code = proc.wait(self.timeout)
            end = time.time()
            print(f"Elapsed time: {end - start} seconds")
            return return_code
        except subprocess.TimeoutExpired:
            print(f"Command timed out after {self.timeout} seconds.")
            terminate_process_group(proc, process_group)
            return TIMEOUT_EXIT_CODE
        except KeyboardInterrupt:
            print("Command interrupted by user.")
            terminate_process_group(proc, process_group)
            return INTERRUPT_EXIT_CODE

    def __get_ci_isa_smoke(self, name=None):
        runlist_path = os.path.realpath(self.isa_smoke_runlist)
        with open(runlist_path) as f:
            runlist = json.load(f)
        base_dir = os.path.normpath(os.path.join(os.path.dirname(runlist_path), runlist["binary_base"]))
        extension_name = self.isa_smoke_extension
        extensions = runlist["extensions"]
        if extension_name is not None:
            extensions = [extension for extension in extensions if extension["name"] == extension_name]
            if not extensions:
                raise ValueError(f"Unknown ISA smoke extension: {extension_name}")
        workloads = [
            os.path.join(base_dir, item["binary"])
            for extension in extensions if extension["enabled"]
            for item in extension["tests"] if item["enabled"]
        ]
        if not workloads:
            if extension_name is None:
                raise ValueError("ISA smoke runlist selects no tests")
            print(f"Skipping ISA smoke extension with no enabled tests: {extension_name}")
        for workload in workloads:
            if not workload.endswith(".bin") or not os.path.isfile(workload):
                raise ValueError(f"Missing or invalid ISA smoke binary: {workload}")
        return workloads

    def __get_ci_misc(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads"
        workloads = [
            "bitmanip/bitMisc.bin",
            "crypto/crypto-riscv64-noop.bin",
            # "coremark_rv64gc_o2/coremark-riscv64-xs.bin",
            # "coremark_rv64gc_o3/coremark-riscv64-xs.bin",
            # "coremark_rv64gcb_o3/coremark-riscv64-xs.bin",
            "nexus-am-workloads/amtest/external_intr-riscv64-xs.bin",
            "nexus-am-workloads/tests/aliastest/aliastest-riscv64-xs.bin",
            "Svinval/rv64mi-p-svinval.bin",
            "pmp/pmp.riscv.bin",
            "nexus-am-workloads/amtest/pmp_test-riscv64-xs.bin",
            "nexus-am-workloads/amtest/sv39_hp_atom_test-riscv64-xs.bin",
            "asid/asid.bin",
            "isa_misc/xret_clear_mprv.bin",
            "isa_misc/satp_ppn.bin",
            "cache-management/softprefetchtest-riscv64-xs.bin",
            "smstateen/rvh_test.bin",
            "zacas/zacas-riscv64-xs.bin",
            "Svpbmt/rvh_test.bin",
            "Svnapot/svnapot-test.bin",
            "Zawrs/Zawrs-zawrs.bin"
        ]
        misc_tests = map(lambda x: os.path.join(base_dir, x), workloads)
        return misc_tests
    
    def __get_ci_rvhtest(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads/H-extension-tests"
        workloads = [
            "riscv-hyp-tests/rvh_test.bin",
            "xvisor_wboxtest/checkpoint.gz",
            "pointer-masking-test/M_HS_test/rvh_test.bin",
            "pointer-masking-test/U_test/hint_UMode_hupmm2/rvh_test.bin",
            "pointer-masking-test/U_test/vu_senvcfgpmm2/rvh_test.bin"
        ]
        rvh_tests = map(lambda x: os.path.join(base_dir, x), workloads)
        return rvh_tests

    def __get_ci_rvvbench(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads"
        workloads = [
            "rvv-bench/poly1305.bin",
            "rvv-bench/mergelines.bin"
        ]
        rvvbench = map(lambda x: os.path.join(base_dir, x), workloads)
        return rvvbench

    def __get_ci_rvvtest(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads/V-extension-tests"
        workloads = [
            "rvv-test/vluxei32.v-0.bin",
            "rvv-test/vlsseg4e32.v-0.bin",
            "rvv-test/vlseg4e32.v-0.bin",
            "rvv-test/vsetvl-0.bin",
            "rvv-test/vsetivli-0.bin",
            "rvv-test/vsuxei32.v-0.bin",
            "rvv-test/vse16.v-0.bin",
            "rvv-test/vsse16.v-1.bin",
            "rvv-test/vlse32.v-0.bin",
            "rvv-test/vsetvli-0.bin",
            "rvv-test/vle16.v-0.bin",
            "rvv-test/vle32.v-0.bin",
            "rvv-test/vfsgnj.vv-0.bin",
            "rvv-test/vfadd.vf-0.bin",
            "rvv-test/vfsub.vf-0.bin",
            "rvv-test/vslide1down.vx-0.bin"
        ]
        rvv_test = map(lambda x: os.path.join(base_dir, x), workloads)
        return rvv_test

    def __get_ci_F16test(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads/vector/F16-tests/build"
        workloads = [
            "rv64uzfhmin-p-fzfhmincvt.bin",
            "rv64uzfh-p-fadd.bin",
            "rv64uzfh-p-fclass.bin",
            "rv64uzfh-p-fcmp.bin",
            "rv64uzfh-p-fcvt.bin",
            "rv64uzfh-p-fcvt_w.bin",
            "rv64uzfh-p-fdiv.bin",
            "rv64uzfh-p-fmadd.bin",
            "rv64uzfh-p-fmin.bin",
            "rv64uzfh-p-ldst.bin",
            "rv64uzfh-p-move.bin",
            "rv64uzfh-p-recoding.bin",
            # Temporarily disabled in CI due to the ongoing vector refactor.
            # "rv64uzvfh-p-vfadd.bin",
            # "rv64uzvfh-p-vfclass.bin",
            # "rv64uzvfh-p-vfcvtfx.bin",
            # "rv64uzvfh-p-vfcvtfxu.bin",
            # "rv64uzvfh-p-vfcvtrxf.bin",
            # "rv64uzvfh-p-vfcvtrxuf.bin",
            # "rv64uzvfh-p-vfcvtxf.bin",
            # "rv64uzvfh-p-vfcvtxuf.bin",
            # "rv64uzvfh-p-vfdiv.bin",
            # "rv64uzvfh-p-vfdown.bin",
            # "rv64uzvfh-p-vfmacc.bin",
            # "rv64uzvfh-p-vfmadd.bin",
            # "rv64uzvfh-p-vfmax.bin",
            # "rv64uzvfh-p-vfmerge.bin",
            # "rv64uzvfh-p-vfmin.bin",
            # "rv64uzvfh-p-vfmsac.bin",
            # "rv64uzvfh-p-vfmsub.bin",
            # "rv64uzvfh-p-vfmul.bin",
            # "rv64uzvfh-p-vfmv.bin",
            # "rv64uzvfh-p-vfncvtff.bin",
            # "rv64uzvfh-p-vfncvtfx.bin",
            # "rv64uzvfh-p-vfncvtfxu.bin",
            # "rv64uzvfh-p-vfncvtrff.bin",
            # "rv64uzvfh-p-vfncvtrxf.bin",
            # "rv64uzvfh-p-vfncvtrxuf.bin",
            # "rv64uzvfh-p-vfncvtxf.bin",
            # "rv64uzvfh-p-vfncvtxuf.bin",
            # "rv64uzvfh-p-vfnmacc.bin",
            # "rv64uzvfh-p-vfnmadd.bin",
            # "rv64uzvfh-p-vfnmsac.bin",
            # "rv64uzvfh-p-vfnmsub.bin",
            # "rv64uzvfh-p-vfrdiv.bin",
            # "rv64uzvfh-p-vfrec7.bin",
            # "rv64uzvfh-p-vfredmax.bin",
            # "rv64uzvfh-p-vfredmin.bin",
            # "rv64uzvfh-p-vfredosum.bin",
            # "rv64uzvfh-p-vfredusum.bin",
            # "rv64uzvfh-p-vfrsqrt7.bin",
            # "rv64uzvfh-p-vfrsub.bin",
            # "rv64uzvfh-p-vfsgnj.bin",
            # "rv64uzvfh-p-vfsgnjn.bin",
            # "rv64uzvfh-p-vfsgnjx.bin",
            # "rv64uzvfh-p-vfsqrt.bin",
            # "rv64uzvfh-p-vfsub.bin",
            # "rv64uzvfh-p-vfup.bin",
            # "rv64uzvfh-p-vfwadd.bin",
            # "rv64uzvfh-p-vfwadd-w.bin",
            # "rv64uzvfh-p-vfwcvtff.bin",
            # "rv64uzvfh-p-vfwcvtfx.bin",
            # "rv64uzvfh-p-vfwcvtfxu.bin",
            # "rv64uzvfh-p-vfwcvtrxf.bin",
            # "rv64uzvfh-p-vfwcvtrxuf.bin",
            # "rv64uzvfh-p-vfwcvtxf.bin",
            # "rv64uzvfh-p-vfwcvtxuf.bin",
            # "rv64uzvfh-p-vfwmacc.bin",
            # "rv64uzvfh-p-vfwmsac.bin",
            # "rv64uzvfh-p-vfwmul.bin",
            # "rv64uzvfh-p-vfwnmacc.bin",
            # "rv64uzvfh-p-vfwnmsac.bin",
            # "rv64uzvfh-p-vfwredosum.bin",
            # "rv64uzvfh-p-vfwredusum.bin",
            # "rv64uzvfh-p-vfwsub.bin",
            # "rv64uzvfh-p-vfwsub-w.bin",
            # "rv64uzvfh-p-vmfeq.bin",
            # "rv64uzvfh-p-vmfge.bin",
            # "rv64uzvfh-p-vmfgt.bin",
            # "rv64uzvfh-p-vmfle.bin",
            # "rv64uzvfh-p-vmflt.bin",
            # "rv64uzvfh-p-vmfne.bin"
        ]
        f16_test = map(lambda x: os.path.join(base_dir, x), workloads)
        return f16_test

    def __get_ci_reritest(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads/reri_test"
        workloads = [
            "reri_test-riscv64-xs.bin"
        ]
        reri_test = map(lambda x: os.path.join(base_dir, x), workloads)
        return reri_test

    def __get_ci_iopmptest(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads/iopmp"
        workloads = [
            "iopmp-riscv64-xs.bin"
        ]
        iopmp_test = map(lambda x: os.path.join(base_dir, x), workloads)
        return iopmp_test

    def __get_ci_frontend_misc_test(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads/frontend"
        workloads = [
            # test single instruction fetch across page boundary, with different combinations of page attributes/permissions
            "crosspage-fetch/pad2b_page1_exec_page2_exec-riscv64-xs.bin",       # normal
            "crosspage-fetch/pad2b_page1_exec_page2_exec_io-riscv64-xs.bin",    # normal -> mmio
            "crosspage-fetch/pad2b_page1_exec_page2_none-riscv64-xs.bin",       # normal -> page fault
            "crosspage-fetch/pad2b_page1_exec_page2_io-riscv64-xs.bin",         # normal -> mmio page fault
            "crosspage-fetch/pad2b_page1_exec_io_page2_exec-riscv64-xs.bin",    # mmio -> normal
            "crosspage-fetch/pad2b_page1_exec_io_page2_exec_io-riscv64-xs.bin", # mmio
            "crosspage-fetch/pad2b_page1_exec_io_page2_none-riscv64-xs.bin",    # mmio -> page fault
            "crosspage-fetch/pad2b_page1_exec_io_page2_io-riscv64-xs.bin",      # mmio -> mmio page fault
            "crosspage-fetch/pad2b_page1_none_page2_exec-riscv64-xs.bin",       # page fault
            "crosspage-fetch/pad2b_page1_none_page2_exec_io-riscv64-xs.bin",    # page fault -> mmio
            # test fetching from non-canonical pc
            "fetch-canonical-check-test/sv39-riscv64-xs.bin",          # fall-through to a non-canonical pc (bpu)
            "fetch-canonical-check-test/sv39-half-rvi-riscv64-xs.bin", # fall-through to a non-canonical pc (bpu), with a rvi crossing page
            "fetch-canonical-check-test/sv39-beqz-riscv64-xs.bin",     # branch to a non-canonical pc (branchUnit)
            "fetch-canonical-check-test/sv39-jal-riscv64-xs.bin",      # jump to a non-canonical pc (ifu)
            "fetch-canonical-check-test/sv39-jalr-riscv64-xs.bin",     # indirect jump to a non-canonical pc (jumpUnit)
            "fetch-canonical-check-test/sv39-mret-riscv64-xs.bin",     # mret to a non-canonical pc (csr)
            "fetch-canonical-check-test/sv39-sret-riscv64-xs.bin",     # sret to a non-canonical pc (csr)
            # test fetching from non-canonical pc again, but in sv48x4 mode
            "fetch-canonical-check-test/sv48x4-riscv64-xs.bin",
            "fetch-canonical-check-test/sv48x4-half-rvi-riscv64-xs.bin",
            "fetch-canonical-check-test/sv48x4-beqz-riscv64-xs.bin",
            "fetch-canonical-check-test/sv48x4-jal-riscv64-xs.bin",
            "fetch-canonical-check-test/sv48x4-jalr-riscv64-xs.bin",
            "fetch-canonical-check-test/sv48x4-mret-riscv64-xs.bin",
            "fetch-canonical-check-test/sv48x4-sret-riscv64-xs.bin",
            # we also have sv39x4, sv48, sv57, but 39 and 48x4 should cover all situation, so these are not included in the ci test.
        ]
        return map(lambda x: os.path.join(base_dir, x), workloads)

    def __get_ci_mc(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads"
        workloads = [
            "nexus-am-workloads/tests/dualcoretest/ldvio-riscv64-xs.bin"
        ]
        mc_tests = map(lambda x: os.path.join(base_dir, x), workloads)
        return mc_tests

    def __get_ci_nodiff(self, name=None):
        base_dir = "/nfs/home/share/ci-workloads"
        workloads = [
            "cache-management/cacheoptest-riscv64-xs.bin"
        ]
        tests = map(lambda x: os.path.join(base_dir, x), workloads)
        return tests

    def __am_apps_path(self, bench):
        base_dir = '/nfs/home/share/ci-workloads/nexus-am-workloads/apps'
        filename = f"{bench}-riscv64-xs.bin"
        return [os.path.join(base_dir, bench, filename)]

    def __get_ci_workloads(self, name):
        workloads = {
            "linux-hello": "bbl.bin",
            "linux-hello-smp": "bbl.bin",
            "linux-hello-opensbi": "fw_payload.bin",
            "linux-hello-smp-opensbi": "fw_payload.bin",
            "linux-hello-new": "bbl.bin",
            "linux-hello-smp-new": "bbl.bin",
            "povray": "_700480000000_.gz",
            "mcf": "_17520000000_.gz",
            "xalancbmk": "_266100000000_.gz",
            "gcc": "_39720000000_.gz",
            "namd": "_434640000000_.gz",
            "milc": "_103620000000_.gz",
            "lbm": "_140840000000_.gz",
            "gromacs": "_275480000000_.gz",
            "wrf": "_1916220000000_.gz",
            "astar": "_122060000000_.gz",
            "hmmer-Vector": "_6598_0.250135_.zstd"
        }
        if name in workloads:
            return [os.path.join("/nfs/home/share/ci-workloads", name, workloads[name])]
        # select a random SPEC checkpoint
        assert(name == "random")
        all_cpt_dir = [
            "/nfs/home/share/checkpoints_profiles/spec06_rv64gcb_o2_20m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec06_rv64gcb_o3_20m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec06_rv64gc_o2_20m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec06_rv64gc_o2_50m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec17_rv64gcb_o2_20m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec17_rv64gcb_o3_20m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec17_rv64gc_o2_50m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec17_speed_rv64gcb_o3_20m/take_cpt",
            "/nfs/home/share/checkpoints_profiles/spec06_rv64gcb_O3_20m_gcc12.2.0-intFpcOff-jeMalloc/zstd-checkpoint-0-0-0",
            "/nfs/home/share/checkpoints_profiles/spec06_gcc15_rv64gcbv_O3_lto_base_nemu_single_core_NEMU_archgroup_2024-10-12-16-05/checkpoint-0-0-0"
        ]
        all_gcpt = load_all_gcpt(all_cpt_dir)
        return [random.choice(all_gcpt)]

    def __get_ci_workloads_instr_trace(self, name):
        workloads = {
            "xalancbmk": "xalancbmk_266100000000_5000000I.trace",
            "milc": "milc_103620000000_5000000I.trace",
            "astar": "astar_122060000000_5000000I.trace",
        }
        if name in workloads:
            return os.path.join("/nfs/home/share/ci-workloads", name, workloads[name])
        return ""

    def __get_ci_tracertl(self, name):
        # traces recorded by NEMU, run with --tracertl; see README.txt next to them
        if name == "tracertl-tests":
            return sorted(glob.glob("/nfs/home/share/ci-workloads/tracertl/tests/*.trace.zstd"))
        # same image as the exec coremark, see __am_apps_path
        return ["/nfs/home/share/ci-workloads/tracertl/coremark/coremark-riscv64-xs.trace.zstd"]

    def run_ci(self, test):
        all_tests = {
            "isa-smoke": self.__get_ci_isa_smoke,
            "misc-tests": self.__get_ci_misc,
            "mc-tests": self.__get_ci_mc,
            "nodiff-tests": self.__get_ci_nodiff,
            "rvh-tests": self.__get_ci_rvhtest,
            "microbench": self.__am_apps_path,
            "coremark": self.__am_apps_path,
            "coremark-1-iteration": self.__am_apps_path,
            # Temporarily disabled in CI due to the ongoing vector refactor.
            # "rvv-bench": self.__get_ci_rvvbench,
            # "rvv-test": self.__get_ci_rvvtest,
            "f16_test": self.__get_ci_F16test,
            "reri-test": self.__get_ci_reritest,
            "iopmp-test": self.__get_ci_iopmptest,
            "frontend-misc-test": self.__get_ci_frontend_misc_test,
            "tracertl-tests": self.__get_ci_tracertl,
            "tracertl-coremark": self.__get_ci_tracertl,
        }
        for target in all_tests.get(test, self.__get_ci_workloads)(test):
            print(target)
            ret = self.run_emu(target)
            if ret:
                print(f"Failed workload: {target} (exit code: {ret})")
                if self.args.default_wave_home != self.args.wave_home:
                    print("copy wave file to " + self.args.wave_home)
                    self.__exec_cmd(f"cp $NOOP_HOME/build/*.vcd $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/*.fst $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/emu $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/rtl/SimTop.v $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/*.db $WAVE_HOME")
                return ret
        return 0

    def run_ci_vcs(self, test):
        all_tests = {
            "misc-tests": self.__get_ci_misc,
            "mc-tests": self.__get_ci_mc,
            "nodiff-tests": self.__get_ci_nodiff,
            "rvh-tests": self.__get_ci_rvhtest,
            "microbench": self.__am_apps_path,
            "coremark": self.__am_apps_path,
            "coremark-1-iteration": self.__am_apps_path,
            # Temporarily disabled in CI due to the ongoing vector refactor.
            # "rvv-bench": self.__get_ci_rvvbench,
            # "rvv-test": self.__get_ci_rvvtest,
            "f16_test": self.__get_ci_F16test,
            "reri-test": self.__get_ci_reritest,
            "iopmp-test": self.__get_ci_iopmptest,
            "frontend-misc-test": self.__get_ci_frontend_misc_test,
        }
        for target in all_tests.get(test, self.__get_ci_workloads)(test):
            print(target)
            ret = self.run_simv(target)
            if ret:
                if self.args.default_wave_home != self.args.wave_home:
                    print("copy wave file to " + self.args.wave_home)
                    self.__exec_cmd(f"cp $NOOP_HOME/build/*.fsdb $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/simv $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/rtl/SimTop.v $WAVE_HOME")
                    self.__exec_cmd(f"cp $NOOP_HOME/build/*.db $WAVE_HOME")
                return ret
        return 0

def get_free_cores(n: int, max_retry: int = 120) -> Tuple[int, int, int]:
    '''get contiguous free N cores that numactl can bind to, return (numa_node, start_core, end_core)'''
    # Keep the affinity-based selection in sync with env-scripts/perf_trigger/modules/get_free_cores.py.
    MEMORY_RESERVED_ABS = 20 * 1024 * 1024 * 1024
    MEMORY_RESERVED_RATIO = 0.1
    MAX_BOUND_CORES = 16
    RESERVATION_SECONDS = 60
    RESERVATION_NAME = "get-free-cores-reservation"
    BOUND_TASK_STATUSES = (
        psutil.STATUS_RUNNING,
        psutil.STATUS_DISK_SLEEP,
        psutil.STATUS_WAKING,
        psutil.STATUS_WAITING,
    )

    def check_memory() -> bool:
        memory = psutil.virtual_memory()
        reserved = max(memory.total * MEMORY_RESERVED_RATIO, MEMORY_RESERVED_ABS)
        return memory.available > reserved

    def get_numa_count() -> int:
        '''get numa node count'''
        node_dir = pathlib.Path("/sys/devices/system/node/")
        return len(list(node_dir.glob("node*")))

    def get_physical_cores() -> Set[int]:
        '''get all physical cores'''
        count = psutil.cpu_count(logical=False)
        if count is None:
            raise RuntimeError("Failed to get physical core count")
        return set(range(count))

    def get_usable_cores() -> Set[int]:
        '''get all cores current process can bind to'''
        return os.sched_getaffinity(0)

    def iter_bound_processes():
        for proc in psutil.process_iter(["cpu_affinity", "status", "name"]):
            try:
                affinity = set(proc.info["cpu_affinity"] or ())
                if not affinity or len(affinity) > MAX_BOUND_CORES:
                    continue
                status = proc.info["status"]
                active = status in BOUND_TASK_STATUSES
                if not active and status != psutil.STATUS_SLEEPING:
                    continue

                for thread in proc.threads():
                    if thread.id == proc.pid:
                        continue
                    try:
                        affinity.update(os.sched_getaffinity(thread.id))
                        if not active:
                            active = psutil.Process(thread.id).status() in BOUND_TASK_STATUSES
                    except (ProcessLookupError, PermissionError, psutil.NoSuchProcess, psutil.AccessDenied):
                        continue

                if len(affinity) <= MAX_BOUND_CORES and (
                    active or (proc.info["name"] == "sleep" and proc.cmdline()[:1] == [RESERVATION_NAME])
                ):
                    yield proc, affinity
            except (psutil.NoSuchProcess, psutil.AccessDenied, psutil.ZombieProcess):
                pass

    def get_bound_core_counts() -> Counter:
        counts = Counter()
        for _, affinity in iter_bound_processes():
            counts.update(affinity)
        return counts

    def detect(n: int) -> Tuple[bool, int, int, int]:
        if n <= 0 or n > MAX_BOUND_CORES:
            raise ValueError(f"Requested core count must be between 1 and {MAX_BOUND_CORES}")
        if not check_memory():
            return (False, 0, 0, 0)

        numa_count = get_numa_count()
        phy_cores = get_physical_cores() # invariant, get once
        num_core = len(phy_cores)
        num_window = num_core // n
        candidates = phy_cores & get_usable_cores()
        bound_counts = get_bound_core_counts()
        for i in random.sample(range(num_window), num_window):
            window = range(i * n, i * n + n)
            if not set(window).issubset(candidates):
                continue
            if any(bound_counts[core] for core in window):
                continue

            success = False
            proc = subprocess.Popen(
                [RESERVATION_NAME, str(RESERVATION_SECONDS)],
                executable="sleep",
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                start_new_session=True,
            )
            try:
                os.sched_setaffinity(proc.pid, window)

                time.sleep(random.uniform(0, 10))
                bound_counts = get_bound_core_counts()
                if proc.poll() is not None:
                    continue
                if any(bound_counts[core] != 1 for core in window):
                    continue

                # Do not kill reservation here, let it expire naturally.
                result = (
                    True,
                    (int)(((i * n) % num_core) // (num_core // numa_count)),
                    (int)(i * n),
                    (int)(i * n + n - 1),
                )
                success = True
                return result
            finally:
                # Kill reservation if collision detected or reservation expired.
                if not success:
                    proc.terminate()
                    proc.wait()

        return (False, 0, 0, 0)

    for _ in range(max_retry):
        success, node, start_core, end_core = detect(n)
        if success:
            print(f"Found free cores: {start_core}-{end_core} on NUMA node {node}")
            return (node, start_core, end_core)
        print("No free cores found, retry after 60 seconds...")
        time.sleep(60)

    raise RuntimeError(f"Failed to find {n} free cores after {max_retry} retries")

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description='Python wrapper for XiangShan')
    parser.add_argument('workload', nargs='?', type=str, default="",
                        help='input workload file in binary format')
    # actions
    parser.add_argument('--build', action='store_true', help='build XS emu')
    parser.add_argument('--generate', action='store_true', help='generate XS verilog')
    parser.add_argument('--vcs-gen', action='store_true', help='generate XS sim verilog for vcs')
    parser.add_argument('--vcs-build', action='store_true', help='build XS simv')
    parser.add_argument('--ci', nargs='?', type=str, const="", help='run CI tests (isa-smoke selects ISA tests)')
    parser.add_argument('--isa-smoke-runlist', default='/nfs/home/share/ci-workloads/isa-smoke-tests/runlist.json',
                        help='path to the ISA smoke test runlist')
    parser.add_argument('--isa-smoke-extension', type=str,
                        help='run only the named ISA smoke extension (all enabled extensions by default)')
    parser.add_argument('--ci-vcs', nargs='?', type=str, const="", help='run CI tests on simv')
    parser.add_argument('--clean', action='store_true', help='clean up XiangShan CI workspace')
    parser.add_argument('--timeout', nargs='?', type=int, default=None, help='timeout (in seconds)')
    # environment variables
    parser.add_argument('--nemu', nargs='?', type=str, help='path to nemu')
    parser.add_argument('--am', nargs='?', type=str, help='path to nexus-am')
    parser.add_argument('--dramsim3', nargs='?', type=str, help='path to dramsim3')
    parser.add_argument('--wave-dump', nargs='?', type=str , help='path to dump wave')
    # chisel arguments
    parser.add_argument('--enable-log', action='store_true', help='enable log')
    parser.add_argument('--num-cores', type=int, help='number of cores')
    # makefile arguments
    parser.add_argument('--release', action='store_true', help='enable release')
    parser.add_argument('--spike', action='store_true', help='enable spike diff')
    parser.add_argument('--with-constantin', action='store_true', help='enable constantin')
    parser.add_argument('--with-dramsim3', action='store_true', help='enable dramsim3')
    parser.add_argument('--threads', nargs='?', type=int, help='number of emu threads')
    parser.add_argument('--make-threads', nargs='?', type=int, help='number of make threads', default=200)
    parser.add_argument('--trace', action='store_true', help='enable vcd waveform')
    parser.add_argument('--trace-fst', action='store_true', help='enable fst waveform')
    parser.add_argument('--trace-all', action='store_true', help='enable EMU_TRACE_ALL for makefile')
    parser.add_argument('--config', nargs='?', type=str, help='config')
    parser.add_argument('--yaml-config', nargs='?', type=str, help='yaml config')
    parser.add_argument('--emu-optimize', nargs='?', type=str, help='verilator optimization letter')
    parser.add_argument('--xprop', action='store_true', help='enable xprop for vcs')
    parser.add_argument('--issue', nargs='?', type=str, help='CHI issue')
    parser.add_argument('--llc', nargs='?', type=str, help='LLC backend (OpenLLC or ZhuJiang)')
    parser.add_argument('--simfrontend', action='store_true', help='enable the simfrontend')
    parser.add_argument('--tracertl', action='store_true', help='build the TraceRTL emu, or run it on traces')
    # emu arguments
    parser.add_argument('--numa', action='store_true', help='use numactl')
    parser.add_argument('--numa-max-retry', type=int, default=120, help='max retry to find free numa cores')
    parser.add_argument('--diff', nargs='?', default="./ready-to-run/riscv64-nemu-interpreter-so", type=str, help='nemu so')
    parser.add_argument('--max-instr', nargs='?', type=int, help='max instr')
    parser.add_argument('--disable-fork', action='store_true', help='disable lightSSS')
    parser.add_argument('--no-diff', action='store_true', help='disable difftest')
    parser.add_argument('--ram-size', nargs='?', type=str, help='manually set simulation memory size (8GB by default)')
    parser.add_argument('--gcpt-restore-bin', type=str, default="", help="specify the bin used to restore from gcpt")
    parser.add_argument('--instr-trace', type=str, default="", help="run the test with the trace of the simfrontend")
    parser.add_argument('--seed', type=int, help="run emu with the given random seed")
    parser.add_argument('--flash', type=str, help="Path to flash image for copy_and_run")
    # both makefile and emu arguments
    parser.add_argument('--dump-db', '--enable-db', dest='enable_db', action='store_true', help='enable chiseldb dump')
    parser.add_argument('--enable-rolling', action='store_true', help='enable rolling db dump, implies --enable-db')
    parser.add_argument('--db-path', type=str, help='dump chiseldb to the specified file path')
    parser.add_argument('--pgo', nargs='?', type=str, help='workload for pgo (null to disable pgo)')
    parser.add_argument('--pgo-max-cycle', nargs='?', default=400000, type=int, help='maximun cycle to train pgo')
    parser.add_argument('--pgo-emu-args', nargs='?', default='--no-diff', type=str, help='emu arguments for pgo')
    parser.add_argument('--llvm-profdata', nargs='?', type=str, help='corresponding llvm-profdata command of clang to compile emu, do not set with GCC')
    parser.add_argument('--emulator', choices=['verilator', 'gsim', 'grhsim'], default='verilator', type=str, help='use [verilator,gsim,grhsim] to compile emu')

    args = parser.parse_args()

    xs = XiangShan(args)
    ret = xs.run(args)

    sys.exit(ret)
