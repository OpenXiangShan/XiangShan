#!/usr/bin/env python3
"""Result-local GSIM MT integration for the pinned DiffTest revision; never patch shared CI tools."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from gsim_ci_runtime import positive

GSIM_RUNTIME = '''#include "simulator.h"
#include <cstdio>
#include <cstdlib>
#include <string>

static SSimTop *create_gsim_model() {
#ifdef GSIM_MT_MODEL
  static_assert(SSimTop::kMtWorkerCount == EMU_THREAD, "GSIM model/EMU thread mismatch");
  char threads[16];
  std::snprintf(threads, sizeof(threads), "%d", EMU_THREAD);
  const char *requested = std::getenv("GSIM_THREADS");
  if (requested && std::string(requested) != threads) {
    std::fprintf(stderr, "GSIM_THREADS disagrees with compiled model width\\n");
    std::abort();
  }
  setenv("GSIM_THREADS", threads, 1);
  setenv("GSIM_MT_EXECUTOR", "dense", 1);
  setenv("GSIM_MT_CPU_AFFINITY", "auto", 1);
  std::fprintf(stderr, "[gsim-mt] generated workers=%d, GSIM_THREADS=%s, executor=dense\\n",
               SSimTop::kMtWorkerCount, threads);
#endif
  return new SSimTop;
}

GsimSim::GsimSim() : dut(create_gsim_model()) {}

GsimSim::~GsimSim() {
  delete dut;
}
'''


def prepare(source, output, threads):
    source, output = Path(source), Path(output)
    threads = positive(threads)
    output.mkdir(parents=True, exist_ok=True)
    mk = source / 'difftest/gsim.mk'
    runtime = source / 'difftest/src/test/csrc/gsim/gsim.cpp'
    old = mk.read_text()
    if '# CI_GSIM_MT_V1' not in old:
        anchor = 'GSIM_FLAGS = --supernode-max-size=15 --cpp-max-size-KB=8192 --sep-mod=__DOT__ --sep-aggr=__DOT__'
        if old.count(anchor) != 1 or 'GsimSim::GsimSim() : dut(new SSimTop) {}' not in runtime.read_text():
            raise ValueError('unexpected DiffTest source; refusing a guessed MT patch')
        new = '''# CI_GSIM_MT_V1: explicit opt-in, serial builds keep their previous defaults.
GSIM_MT_MODE ?= off
GSIM_MT_TARGET_TASKS ?= 1200
GSIM_MT_LOOKAHEAD_WINDOW ?= 64
ifeq ($(GSIM_MT_MODE),on)
GSIM_FLAGS = --mt-mode=on --mt-target-tasks=$(GSIM_MT_TARGET_TASKS) --mt-scheduler=heft --mt-lookahead-window=$(GSIM_MT_LOOKAHEAD_WINDOW) --cpp-max-size-KB=4096 --sep-mod=__DOT__ --sep-aggr=__DOT__
export GSIM_THREADS := $(EMU_THREADS)
else
''' + anchor + '\nendif'
        old = old.replace(anchor, new)
        flag = 'GSIM_CXXFLAGS += $(EMU_OPTIMIZE) -fbracket-depth=2048 -Wno-parentheses-equality $(PGO_CFLAGS)'
        if old.count(flag) != 1:
            raise ValueError('unexpected GSIM compiler flag anchor')
        old = old.replace(flag, flag + '\nifeq ($(GSIM_MT_MODE),on)\nGSIM_CXXFLAGS += -DGSIM_MT_MODEL -DGSIM_MT_DENSE_OWNER_READY_FLAGS_COMPILE=1\nendif')
        shutil.copy2(mk, output / 'gsim.mk.before')
        shutil.copy2(runtime, output / 'gsim.cpp.before')
        # Retain the original license header.
        text = runtime.read_text(); text = text[:text.index('#include "simulator.h"')] + GSIM_RUNTIME
        mk.write_text(old); runtime.write_text(text)
    report = {'threads': threads, 'gsim_mt_mode': 'on' if threads > 1 else 'off',
              'source': str(source.resolve()), 'files': {str(p.relative_to(source)): hashlib.sha256(p.read_bytes()).hexdigest() for p in [mk, runtime]}}
    (output / 'prepare.json').write_text(json.dumps(report, indent=2) + '\n')
    return report


def stamp(source, spec, threads):
    source, spec = Path(source), Path(spec)
    threads = positive(threads)
    model = source / 'build/gsim-compile/model'
    header = (model / 'SimTop.h').read_text()
    width = re.search(r'kMtWorkerCount\s*=\s*(\d+)\s*;', header)
    if (threads > 1 and (not width or int(width[1]) != threads)) or (threads == 1 and width):
        raise ValueError('actual generated model is not the requested serial/MT width')
    records = [json.loads(x) for x in (spec / 'gsim-compile.jsonl').read_text().splitlines() if x.strip()]
    seen = set()
    for record in records:
        argv = record['argv']
        paths = [str(Path(x).resolve()) for x in argv if x.endswith('.cpp') and str(model) in x]
        if '-c' not in argv or not paths:
            continue
        if (record.get('returncode') != 0 or f'-DEMU_THREAD={threads}' not in argv
                or ('-DGSIM_MT_MODEL' in argv) != (threads > 1)):
            raise ValueError('actual compile receipt has the wrong GSIM thread mode')
        seen.update(paths)
    if not {str(x.resolve()) for x in model.glob('*.cpp')}.issubset(seen) or not seen:
        raise ValueError('incomplete model compile receipts')
    manifest = json.loads((spec / 'build-validation.json').read_text())
    if manifest.get('emu_threads') != threads:
        raise ValueError('static build thread count mismatch')
    training = json.loads((spec / 'bolt/training.json').read_text())
    if training.get('status') != 'passed':
        raise ValueError('per-hart BOLT training did not pass')
    allocated = set()
    for phase in training['phases']:
        cpus = [int(x) for x in str(phase['host_cpu']).split(',')]
        if len(cpus) != threads or sorted(cpus) != list(range(min(cpus), min(cpus) + threads)):
            raise ValueError('BOLT training did not use a contiguous per-EMU core block')
        if allocated.intersection(cpus):
            raise ValueError('overlapping PGO training core blocks')
        allocated.update(cpus)
        if threads > 1:
            marker = f'[gsim-mt] generated workers={threads}, GSIM_THREADS={threads}, executor=dense'
            if marker not in Path(phase['stderr']).read_text():
                raise ValueError('PGO runtime did not execute requested GSIM worker width')
    proof = {'threads': threads, 'mode': 'on' if threads > 1 else 'off',
             'emu_sha256': manifest['emu_sha256'], 'compiled_model_files': len(seen),
             'scope': 'generated/compiled mode only, not functional correctness'}
    (spec / 'gsim-thread-contract.json').write_text(json.dumps(proof, indent=2) + '\n')
    return proof


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('action', choices=['prepare', 'stamp'])
    p.add_argument('--source', type=Path, required=True); p.add_argument('--spec-dir', type=Path, required=True)
    p.add_argument('--threads', required=True); a = p.parse_args()
    try:
        result = prepare(a.source, a.spec_dir / 'mt-preparation', a.threads) if a.action == 'prepare' else stamp(a.source, a.spec_dir, a.threads)
        print(json.dumps(result)); return 0
    except (ValueError, OSError, KeyError) as e:
        print('GSIM MT preparation failed: ' + str(e), file=sys.stderr); return 1


if __name__ == '__main__':
    raise SystemExit(main())
