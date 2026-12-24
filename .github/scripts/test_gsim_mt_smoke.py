"""Real tiny-model emitter/compiler/runtime test, not a full XiangShan build.

GSIM_MT_TEST_BIN=/path/to/gsim python3 -m unittest discover -s .github/scripts
"""
import importlib.util
import os
from pathlib import Path
import resource
import shlex
import subprocess
import tempfile
import unittest
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
GSIM = os.environ.get('GSIM_MT_TEST_BIN')
FIR = '''FIRRTL version 3.3.0
circuit SimTop :
  module SimTop :
    input clock : Clock
    input reset : UInt<1>
    input x : UInt<8>
    input y : UInt<8>
    output a : UInt<8>
    output b : UInt<8>
    regreset q0 : UInt<8>, clock, reset, UInt<8>(3)
    regreset q1 : UInt<8>, clock, reset, UInt<8>(7)
    connect q0, bits(add(q1, x), 7, 0)
    connect q1, xor(q0, y)
    connect a, q0
    connect b, q1
'''
RUNTIME = '''#include "simulator.h"
GsimSim::GsimSim() : dut(new SSimTop) {
  register_existing_assert();
}
'''
SIMULATOR = '''#include "SimTop.h"
inline void register_existing_assert() {}
class GsimSim {
public:
  SSimTop *dut;
  GsimSim();
  ~GsimSim() { delete dut; }
};
'''
DRIVER = r'''#include "simulator.h"
#include <cstdio>
#include <dirent.h>
int main() {
  GsimSim sim;
  for (int i = 0; i < 64; ++i) {
    sim.dut->set_clock(i & 1);
    sim.dut->set_reset(i < 3 || i == 29);
    sim.dut->set_x(i * 17 + 3);
    sim.dut->set_y(i * 11 + 5);
    sim.dut->step();
    std::printf("%d %u %u\n", i, sim.dut->get_a(), sim.dut->get_b());
  }
  DIR *tasks = opendir("/proc/self/task");
  if (!tasks) return 2;
  int count = 0;
  while (auto *entry = readdir(tasks)) if (entry->d_name[0] != '.') ++count;
  closedir(tasks);
  std::fprintf(stderr, "actual_threads=%d\n", count);
}
'''


@unittest.skipUnless(GSIM, 'set GSIM_MT_TEST_BIN for the real emitter/compiler test')
class TinyModelTest(unittest.TestCase):
    def run_cmd(self, argv, env):
        p = subprocess.run(list(map(str, argv)), capture_output=True, text=True, env=env, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        return p

    def test_serial_mt_trace_with_external_environment(self):
        spec = importlib.util.spec_from_file_location('native_xs', ROOT / 'scripts/xiangshan.py')
        native = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(native)
        # Negative launches must not leave multi-GB core dumps.
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        base_env = {k: v for k, v in os.environ.items()
                    if not k.startswith('GSIM_') and k != 'EMU_THREADS'}
        trace = None
        with tempfile.TemporaryDirectory(prefix='ci-gsim-mt-smoke-') as tmp:
            root = Path(tmp)
            design = root / 'SimTop.fir'
            design.write_text(FIR)
            for threads in (1, 2, 4):
                case = root / str(threads)
                case.mkdir()
                runtime = case / 'gsim.cpp'
                runtime.write_text(RUNTIME)
                model = case / 'model'
                model.mkdir()
                env = dict(base_env, GSIM_THREADS=str(threads))
                class Defaults(SimpleNamespace):
                    def __getattr__(self, name):
                        return None
                args = Defaults()
                args.threads, args.emulator = threads, 'gsim'
                args.gsim_mt_mode = 'on' if threads > 1 else 'off'
                make_args = {key: shlex.split(value)[0] for value, key in native.XSArgs.get_makefile_args(args)}
                flags = shlex.split(make_args.get('GSIM_FLAGS', '--mt-mode=off'))
                self.run_cmd([GSIM, *flags, '--dir', model, design], env)
                (model / 'simulator.h').write_text(SIMULATOR)
                (model / 'driver.cpp').write_text(DRIVER)
                exe = case / 'emu'
                self.run_cmd([os.environ.get('GSIM_MT_TEST_CXX', 'clang++'), '-std=c++17', '-O1',
                              '-Wno-parentheses-equality', '-pthread', '-I' + str(model),
                              '-DEMU_THREAD=' + str(threads),
                              *sorted(model.glob('*.cpp')), runtime, '-o', exe], env)
                run_env = dict(base_env)
                if threads > 1:
                    run_env.update(GSIM_MT_EXECUTOR='dense', GSIM_THREADS=str(threads),
                                   GSIM_MT_CPU_AFFINITY='auto')
                result = self.run_cmd([exe], run_env)
                if trace is None:
                    trace = result.stdout
                else:
                    self.assertEqual(result.stdout, trace)
                self.assertIn('actual_threads=' + str(threads), result.stderr)
                if threads > 1:
                    missing = subprocess.run([str(exe)], env=base_env,
                                             capture_output=True, text=True, timeout=10)
                    self.assertNotEqual(missing.returncode, 0)
                    self.assertIn('GSIM_MT_EXECUTOR=dense', missing.stderr)
                    bad = subprocess.run([str(exe)], env=dict(run_env, GSIM_THREADS='99'),
                                         capture_output=True, text=True, timeout=10)
                    self.assertNotEqual(bad.returncode, 0)
                    self.assertIn('runtime GSIM_THREADS must equal generated width', bad.stderr)
                self.assertEqual(runtime.read_text(), RUNTIME)


if __name__ == '__main__':
    unittest.main(verbosity=2)
