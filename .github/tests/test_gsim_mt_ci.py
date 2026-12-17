import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / '.github/scripts'
sys.path.insert(0, str(TOOLS))
import gsim_ci_runtime as runtime
import prepare_gsim_mt as prepare
import generate_gsim_ci_build as build
import run_looppoint_ci as roi
import gsim_bolt_training as bolt_training


def fake_topology(cpus):
    return {c: {'physical': ('0', str(c)), 'numa': ('node0',), 'l3': (str(c // 8),)} for c in cpus}


class PlacementTests(unittest.TestCase):
    def test_default_eight_contiguous(self):
        xs = runtime.blocks(set(range(32)), fake_topology(range(32)), 8)
        self.assertEqual(xs[0], list(range(8)))
        self.assertTrue(all(cs == list(range(cs[0], cs[0] + 8)) for cs in xs))

    def test_holes_not_filled_with_scattered_cores(self):
        allowed = set(range(16)) - {4, 12}
        self.assertEqual(runtime.blocks(allowed, fake_topology(range(16)), 8), [])

    def test_smt_siblings_not_counted_as_physical_cores(self):
        info = fake_topology(range(8)); info[7]['physical'] = info[0]['physical']
        self.assertEqual(runtime.blocks(set(range(8)), info, 8), [])

    def test_other_task_sibling_excluded(self):
        info = fake_topology(range(16))
        xs = runtime.blocks(set(range(16)), info, 8, {info[3]['physical']})
        self.assertTrue(xs)
        self.assertTrue(all(3 not in cs for cs in xs))

    def test_mixed_numa_rejected(self):
        info = fake_topology(range(8)); info[7]['numa'] = ('node1',)
        self.assertEqual(runtime.blocks(set(range(8)), info, 8), [])

    def test_prefers_single_l3(self):
        info = fake_topology(range(20))
        self.assertEqual(runtime.blocks(set(range(4, 20)), info, 8)[0], list(range(8, 16)))

    def test_busy_block_rejected(self):
        self.assertEqual(runtime.blocks(set(range(8)), fake_topology(range(8)), 8, busy={3: 90}), [])

    def test_other_mt_worker_masks_are_excluded(self):
        from unittest.mock import Mock
        import psutil
        proc = Mock(); proc.pid = 100001; proc.cmdline.return_value = ['emu-gsim']
        proc.threads.return_value = [Mock(id=100001), Mock(id=100002)]
        info = fake_topology(range(16))
        with patch.object(psutil, 'process_iter', return_value=[proc]), \
             patch.object(runtime.os, 'sched_getaffinity', side_effect=lambda tid: {2} if tid==100001 else {3}):
            occupied = runtime.occupied_physical(info, psutil)
        self.assertEqual(occupied, {info[2]['physical'], info[3]['physical']})

    def test_threads_not_guest_core_count(self):
        for invalid in [0, -1, 129, '8.0', 'garbage']:
            with self.subTest(invalid=invalid), self.assertRaises((ValueError, TypeError)):
                runtime.positive(invalid)
        self.assertEqual(runtime.positive('8'), 8)

    def test_concurrency_divides_physical_cpus_by_model_width(self):
        with patch.object(roi, 'host_core_limit', return_value=32):
            self.assertEqual(roi.worker_capacity(-1, 94, 128 * 2**30, 8), 4)
            self.assertEqual(roi.worker_capacity(2, 94, 128 * 2**30, 8), 2)

    def test_insufficient_capacity_fails(self):
        with patch.object(roi, 'host_core_limit', return_value=7):
            with self.assertRaises(ValueError):
                roi.worker_capacity(-1, 94, 128 * 2**30, 8)

    def test_single_thread_still_supported(self):
        with patch.object(roi, 'host_core_limit', return_value=16):
            self.assertEqual(roi.worker_capacity(-1, 20, 128 * 2**30, 1), 16)


class BoltTrainingTimeoutTests(unittest.TestCase):
    def test_generated_training_has_no_wall_clock_deadline(self):
        import shlex
        sample = "python3 /skills/bolt_pgo.py --merge-fdata /usr/bin/merge-fdata --preflight\nexport PGO_BOLT_TRAIN_COMMAND='python3 /skills/bolt_pgo.py --merge-fdata /usr/bin/merge-fdata'\n"
        text = build.adapt(sample, '/tools', 32, 2, '/result')
        hook = next(line for line in text.splitlines() if line.startswith('export PGO_BOLT_TRAIN_COMMAND='))
        argv = shlex.split(shlex.split(hook.partition('=')[2])[0])
        self.assertEqual(argv[argv.index('--training-timeout') + 1], 'inf')

    def test_trainer_default_has_no_wall_clock_deadline(self):
        import math
        argv = ['trainer', '--xiangshan-dir', '/source', '--output-dir', '/result', '--cores', '2', '--preflight']
        with patch.object(sys, 'argv', argv), patch.object(bolt_training, 'run', return_value=0) as run:
            self.assertEqual(bolt_training.main(), 0)
        self.assertTrue(math.isinf(run.call_args.args[0].training_timeout))


class BoltTrainingOutputTests(unittest.TestCase):
    def test_new_training_refuses_symlinked_output(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            target = root / 'preserve-me'
            target.mkdir()
            (target / 'training.json').write_text('{"status":"passed"}')
            output = root / 'bolt'
            output.symlink_to(target, target_is_directory=True)

            with self.assertRaisesRegex(ValueError, 'symlinked'):
                with bolt_training.fresh_training_output(output):
                    pass

            self.assertTrue((target / 'training.json').exists())
            self.assertTrue(output.is_symlink())

    def test_new_training_clears_old_bolt_artifacts(self):
        with tempfile.TemporaryDirectory() as tmp:
            output = Path(tmp) / 'bolt'
            (output / 'hart0').mkdir(parents=True)
            (output / 'training.json').write_text('{"status":"passed"}')
            (output / 'hart0/perf.data').write_bytes(b'old large profile')

            output = bolt_training.fresh_training_output(output)
            self.assertEqual(list(output.iterdir()), [])
            (output / 'training.json').write_text('{"status":"running"}')

            self.assertEqual(sorted(p.name for p in output.iterdir()), ['training.json'])
            self.assertFalse((output / 'hart0/perf.data').exists())


class IntegrationTests(unittest.TestCase):
    def fixture(self, root):
        d = root / 'difftest'; (d / 'src/test/csrc/gsim').mkdir(parents=True)
        shutil.copy2(ROOT / 'difftest/gsim.mk', d / 'gsim.mk')
        shutil.copy2(ROOT / 'difftest/src/test/csrc/gsim/gsim.cpp', d / 'src/test/csrc/gsim/gsim.cpp')
        return d

    def test_real_pinned_source_patch_is_idempotent(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); d = self.fixture(root)
            prepare.prepare(root, root / 'proof', 8)
            before = (d / 'gsim.mk').read_bytes()
            prepare.prepare(root, root / 'proof', 8)
            self.assertEqual(before, (d / 'gsim.mk').read_bytes())
            text = before.decode()
            self.assertIn('GSIM_THREADS := $(EMU_THREADS)', text)
            self.assertIn('--mt-mode=on', text)
            self.assertIn('-DGSIM_MT_MODEL', text)
            self.assertIn('GSIM_MT_MODE ?= off', text)

    def test_unknown_source_fails_without_writing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); d = self.fixture(root); (d / 'gsim.mk').write_text('unknown')
            with self.assertRaises(ValueError):
                prepare.prepare(root, root / 'proof', 8)
            self.assertEqual((d / 'gsim.mk').read_text(), 'unknown')

    def test_runtime_adapter_compiles_for_eight_workers(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); d = self.fixture(root); prepare.prepare(root, root / 'proof', 8)
            cxx = shutil.which('clang++-19') or shutil.which('clang++')
            if not cxx: self.skipTest('requires clang')
            (root / 'simulator.h').write_text('struct SSimTop { static constexpr int kMtWorkerCount=8; };\nstruct GsimSim { SSimTop *dut; GsimSim(); ~GsimSim(); };\n')
            (root / 'main.cpp').write_text('#include "simulator.h"\nint main() { GsimSim s; }\n')
            command = [cxx, '-std=c++17', '-DGSIM_MT_MODEL', '-DEMU_THREAD=8', '-I'+str(root),
                       str(d / 'src/test/csrc/gsim/gsim.cpp'), str(root / 'main.cpp'), '-o', str(root / 'run')]
            subprocess.run(command, check=True, capture_output=True)
            env = {k: v for k, v in os.environ.items() if not k.startswith('GSIM_')}
            q = subprocess.run([str(root / 'run')], env=env, capture_output=True, text=True)
            self.assertEqual(q.returncode, 0); self.assertIn('workers=8, GSIM_THREADS=8', q.stderr)
            q = subprocess.run([str(root / 'run')], env=dict(env, GSIM_THREADS='16'), capture_output=True)
            self.assertNotEqual(q.returncode, 0)

    def test_make_mode_flags_follow_thread_choice(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); d = self.fixture(root); prepare.prepare(root, root / 'proof', 8)
            (root / 'test.mk').write_text(f'include {d}/gsim.mk\n.PHONY: inspect\ninspect:\n\t@echo "$(GSIM_FLAGS) | $(GSIM_CXXFLAGS) | $(GSIM_THREADS)"\n')
            for mode, n in [('on', 8), ('off', 1)]:
                q = subprocess.run(['make', '-s', '-f', str(root / 'test.mk'), 'inspect',
                                    'GSIM_MT_MODE='+mode, 'EMU_THREADS='+str(n)], cwd=root, capture_output=True, text=True, check=True)
                self.assertEqual('--mt-mode=on' in q.stdout, mode == 'on')
                self.assertEqual('-DGSIM_MT_MODEL' in q.stdout, mode == 'on')

    def test_bolt_adapter_retains_native_hook(self):
        sample = "python3 /skills/bolt_pgo.py --merge-fdata /usr/bin/merge-fdata --preflight\nexport PGO_BOLT_TRAIN_COMMAND='python3 /skills/bolt_pgo.py --merge-fdata /usr/bin/merge-fdata'\n"
        result = build.adapt(sample, '/repo/.github/scripts', 8, 2, '/result')
        self.assertEqual(result.count('--model-threads 8'), 2)
        self.assertEqual(result.count('--blocks 2'), 2)
        self.assertIn('PGO_BOLT_TRAIN_COMMAND=', result)
        self.assertIn('--runtime-instrumentation-lib libbolt_rt_instr.a', result)
        subprocess.run(['bash', '-n'], input=result, text=True, check=True)

    def test_bolt_adapter_preserves_paths_with_spaces(self):
        import shlex
        sample = "python3 /skills/bolt_pgo.py --merge-fdata /usr/bin/merge-fdata --preflight\nexport PGO_BOLT_TRAIN_COMMAND='python3 /skills/bolt_pgo.py --merge-fdata /usr/bin/merge-fdata'\n"
        result = build.adapt(sample, '/repo with spaces/tools', 8, 2, '/result space')
        hook = next(x for x in result.splitlines() if x.startswith('export PGO_BOLT_TRAIN_COMMAND='))
        command = shlex.split(shlex.split(hook.partition('=')[2])[0])
        self.assertIn('/repo with spaces/tools/gsim_bolt_training.py', command)
        self.assertIn('/result space/pgo-placement', command)
        subprocess.run(['bash', '-n'], input=result, text=True, check=True)

    def test_real_shared_native_generator_adapts_without_building(self):
        import shlex
        generator = Path('/nfs/home/zhengzhongqiang/.codex/skills/xiangshan/xiangshan-run/xiangshan-build-emu/scripts/generate_build_emu_shell.py')
        if not generator.is_file(): self.skipTest('shared native generator unavailable')
        with tempfile.TemporaryDirectory() as tmp:
            spec = Path(tmp)/'result'
            cmd = [sys.executable, str(generator), '--xiangshan-dir', str(ROOT), '--llc', 'ZhuJiang',
                   '--emulator', 'gsim', '--threads', '8', '--make-threads', '8', '--spec-dir', str(spec),
                   '--make-var', 'NUM_CORES=2', '--pgo-method', 'bolt', '--gsim-printf-chunk', '64']
            q = subprocess.run(cmd, capture_output=True, text=True, check=True)
            script = Path(re.search(r'^Generated shell script: (.+)$', q.stdout, re.M)[1])
            text = build.adapt(script.read_text(), TOOLS, 8, 2, spec)
            subprocess.run(['bash', '-n'], input=text, text=True, check=True)
            self.assertIn('verify_bolt_pgo.py', text)
            self.assertIn('verify_emu_config.py', text)
            self.assertIn('scripts/xiangshan.py', text)
            self.assertEqual(text.count('--model-threads 8'), 2)
            hook = next(x for x in text.splitlines() if x.startswith('export PGO_BOLT_TRAIN_COMMAND='))
            command = shlex.split(shlex.split(hook.partition('=')[2])[0])
            self.assertEqual(command[command.index('--threads')+1], '8')

    def test_unknown_generator_fails_closed(self):
        with self.assertRaises(ValueError): build.adapt('unknown', '/tools', 8, 2, '/result')

    def test_validate_rejects_build_run_width_mismatch(self):
        with tempfile.TemporaryDirectory() as tmp:
            s = Path(tmp); (s / 'build-validation.json').write_text(json.dumps({'status': 'static_validated', 'emulator': 'gsim', 'emu_threads': 16}))
            with self.assertRaisesRegex(ValueError, 'thread'):
                runtime.validate(s, 8)

    def test_validate_binds_hash_and_contract(self):
        with tempfile.TemporaryDirectory() as tmp:
            s = Path(tmp); (s / 'emu-gsim').write_bytes(b'fixture'); sha = hashlib.sha256(b'fixture').hexdigest()
            (s / 'build-validation.json').write_text(json.dumps({'status':'static_validated','emulator':'gsim','emu_threads':8,'emu_sha256':sha}))
            (s / 'gsim-thread-contract.json').write_text(json.dumps({'threads':8,'emu_sha256':sha}))
            self.assertEqual(runtime.validate(s, 8)['emu_threads'], 8)
            (s / 'emu-gsim').write_bytes(b'changed')
            with self.assertRaisesRegex(ValueError, 'hash'): runtime.validate(s, 8)

    def test_all_workflow_shell_steps_parse(self):
        import yaml
        for name in ['perf-build.yml', 'perf-run.yml', 'perf-trigger.yml', 'nightly.yml', 'weekly.yml']:
            doc = yaml.safe_load((ROOT / '.github/workflows' / name).read_text())
            for job in doc['jobs'].values():
                for step in job.get('steps', []):
                    if 'run' not in step: continue
                    shell = re.sub(r'\$\{\{.*?\}\}', 'fixture', step['run'])
                    q = subprocess.run(['bash', '-n'], input=shell, text=True, capture_output=True)
                    self.assertEqual(q.returncode, 0, (name, step.get('name'), q.stderr))

    def test_intent_tools_run_from_isolated_workflow_staging(self):
        import yaml
        doc = yaml.load((ROOT / '.github/workflows/perf-build.yml').read_text(), Loader=yaml.BaseLoader)
        names = ['Check selected LoopPoint checkpoint intent', 'Check original full-ROI image intent']
        for name in names:
            with self.subTest(step=name), tempfile.TemporaryDirectory() as tmp:
                step = next(s for s in doc['jobs']['build']['steps'] if s.get('name') == name)
                loop = re.search(r'for FILE in .*?; do\n.*?\n\s*done', step['run'], re.S).group()
                env = dict(os.environ, WORKFLOW_SHA='HEAD', LP_TOOLS=tmp, PYTHONPATH='')
                subprocess.run(['bash', '-euc', loop], cwd=ROOT, env=env, check=True, capture_output=True)
                q = subprocess.run([sys.executable, str(Path(tmp) / 'run_looppoint_ci.py'), '--help'],
                                   cwd=tmp, env=env, capture_output=True, text=True)
                self.assertEqual(q.returncode, 0, q.stderr)
                self.assertIn('--gsim-threads', q.stdout)

    def test_spec_reuses_native_scheduler_without_admission_wrapper(self):
        import yaml
        doc = yaml.load((ROOT / '.github/workflows/perf-run.yml').read_text(), Loader=yaml.BaseLoader)
        step = next(s for s in doc['jobs']['run']['steps'] if s.get('name') == 'Run SPEC CPU checkpoints')
        shell = step['run']
        self.assertIn('EMU_PATH="$SPEC_DIR/emu-${{ inputs.emulator }}"', shell)
        self.assertIn('HOST_THREADS="$GSIM_THREADS"', shell)
        self.assertIn('--threads "$HOST_THREADS"', shell)
        self.assertNotIn('emu-gsim-ci-launch', shell)
        self.assertNotIn('gsim_ci_runtime.py', shell)
        build_text = (ROOT / '.github/workflows/perf-build.yml').read_text()
        self.assertNotIn('emu-gsim-ci-launch', build_text)
        self.assertNotIn('PYWRAPPER', build_text)

    def test_workflow_thread_value_propagates(self):
        import yaml
        doc = yaml.load((ROOT / '.github/workflows/perf-trigger.yml').read_text(), Loader=yaml.BaseLoader)
        self.assertEqual(doc['on']['workflow_dispatch']['inputs']['gsim_threads']['default'], '8')
        self.assertIn('gsim_threads', doc['jobs']['build']['with'])
        self.assertIn('needs.build.outputs.GSIM_THREADS', doc['jobs']['run']['with']['gsim_threads'])
        text = (ROOT / '.github/workflows/perf-run.yml').read_text()
        self.assertIn('--threads "$HOST_THREADS"', text)
        self.assertIn('--gsim-threads "$LP_GSIM_THREADS"', text)
        self.assertIn('--emu-path "$EMU_PATH"', text)


if __name__ == '__main__':
    unittest.main()
