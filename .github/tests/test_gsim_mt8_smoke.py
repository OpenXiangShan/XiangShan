"""Opt-in actual GSIM MT8 emitter/compiler/runtime differential smoke.
GSIM_MT_TEST_BIN=/path/to/gsim python3 -m unittest discover -s .github/tests -p '*smoke.py' -v
"""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

TOOLS = Path(__file__).resolve().parents[1] / 'scripts'
GSIM = os.environ.get('GSIM_MT_TEST_BIN')


@unittest.skipUnless(GSIM, 'set GSIM_MT_TEST_BIN for actual tool smoke')
class Mt8Smoke(unittest.TestCase):
    def test_real_serial_vs_mt8(self):
        cxx = shutil.which('clang++-19')
        self.assertTrue(cxx)
        with tempfile.TemporaryDirectory(prefix='gsim-ci-mt8-') as temp:
            work = Path(temp)
            fir = work/'Smoke.fir'
            fir.write_text('''FIRRTL version 3.3.0
circuit Smoke :
  module Smoke :
    input clock : Clock
    input reset : UInt<1>
    input enable : UInt<1>
    regreset counter : UInt<32>, clock, reset, UInt<32>(0)
    connect counter, tail(add(counter, UInt<32>(1)), 1)
    printf(clock, enable, "counter=%d\\n", counter)
''')
            harness = work/'main.cpp'
            harness.write_text('''#include "Smoke.h"
#include <cstdlib>
#include <dirent.h>
int main() {
  SSmoke dut;
  for (int cycle=0; cycle<14; ++cycle) {
    dut.set_clock(cycle & 1);
    dut.set_reset(cycle<2);
    dut.set_enable(cycle>=2);
    dut.step();
  }
  DIR *tasks = opendir("/proc/self/task");
  if (!tasks) return 70;
  int count = 0;
  while (auto *entry = readdir(tasks)) if (entry->d_name[0] != '.') ++count;
  closedir(tasks);
  return count == std::atoi(std::getenv("GSIM_THREADS")) ? 0 : 71;
}
''')
            outputs = []
            for threads in [1, 8]:
                directory = work/str(threads); directory.mkdir()
                env = {k:v for k,v in os.environ.items() if not k.startswith(('GSIM_MT_', 'GSIM_EMIT_', 'GSIM_THREADS'))}
                env['GSIM_EMIT_PRINTF_CHUNK'] = '64'
                command = [GSIM, '--dir', str(directory)]
                if threads>1:
                    env['GSIM_THREADS'] = str(threads)
                    command += ['--mt-mode=on', '--mt-target-tasks=64', '--mt-lookahead-window=64']
                q = subprocess.run(command+[str(fir)], env=env, capture_output=True, text=True, timeout=90)
                self.assertEqual(q.returncode, 0, q.stdout+q.stderr)
                header = (directory/'Smoke.h').read_text()
                if threads>1: self.assertIn('kMtWorkerCount = 8', header)
                exe = directory/'run'
                cmd = [cxx,'-std=c++17','-O1','-pthread','-DGSIM_MT_DENSE_OWNER_READY_FLAGS_COMPILE=1',
                       '-Wno-parentheses-equality','-I'+str(directory),*map(str,directory.glob('*.cpp')),str(harness),'-o',str(exe)]
                q = subprocess.run(cmd, capture_output=True,text=True,timeout=90)
                self.assertEqual(q.returncode,0,q.stdout+q.stderr)
                q = subprocess.run([sys.executable,str(TOOLS/'gsim_ci_runtime.py'),'run','--threads',str(threads),
                                    '--receipt',str(directory/'placement.json'),'--wait-seconds','30','--',str(exe)],
                                   env=env,capture_output=True,text=True,timeout=60)
                self.assertEqual(q.returncode,0,q.stdout+q.stderr)
                placement=json.loads((directory/'placement.json').read_text())
                self.assertEqual(placement['cpus'],list(range(placement['cpus'][0],placement['cpus'][0]+threads)))
                self.assertEqual(placement['returncode'],0)
                self.assertIn('counter=',q.stderr)
                outputs.append(q.stderr)
            self.assertEqual(*outputs)


if __name__=='__main__':unittest.main()
