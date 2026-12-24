"""External MT configuration through the unchanged DiffTest interface."""
import importlib.util
from pathlib import Path
import shlex
from types import SimpleNamespace
import unittest

ROOT = Path(__file__).resolve().parents[2]


class NativeMtTest(unittest.TestCase):
    def args(self, mode, threads, backend='gsim'):
        spec = importlib.util.spec_from_file_location('native_xs', ROOT/'scripts/xiangshan.py')
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        # Only exercise the real Make argument renderer; no elaboration/build.
        class Defaults(SimpleNamespace):
            def __getattr__(self, name):
                return None
        obj = Defaults()
        obj.threads, obj.emulator, obj.gsim_mt_mode = threads, backend, mode
        return {key: shlex.split(value)[0] for value,key in module.XSArgs.get_makefile_args(obj)}

    def test_native_make_receives_mt_flags_and_width(self):
        args = self.args('on', 8)
        self.assertIn('GSIM_FLAGS', args, 'native MT flags are missing')
        self.assertIn('--mt-mode=on', args['GSIM_FLAGS'])
        self.assertEqual(args['GSIM_THREADS'], '8')
        self.assertEqual(args['EMU_THREADS'], '8')

    def test_serial_make_does_not_override_legacy_emitter(self):
        self.assertNotIn('GSIM_FLAGS', self.args('off', 1))

    def test_mt_requires_gsim_and_positive_explicit_width(self):
        for width, backend in [(None,'gsim'), (0,'gsim'), (8,'verilator')]:
            with self.assertRaises(ValueError):
                self.args('on', width, backend)

    def test_no_source_rewriting_helper_remains(self):
        self.assertFalse((ROOT/'.github/scripts/gsim_mt_ci.py').exists())
        self.assertFalse((ROOT/'.github/scripts/gsim_ci_runtime.py').exists())

    def test_workflow_passes_environment_to_remote_command(self):
        text=(ROOT/'.github/workflows/perf-run.yml').read_text()
        self.assertIn('--emu-env', text)
        self.assertIn('GSIM_MT_EXECUTOR=dense', text)
        self.assertNotIn('gsim-thread-contract.json', text)

    def test_build_uses_native_generator_directly(self):
        text=(ROOT/'.github/workflows/perf-build.yml').read_text()
        self.assertNotIn('gsim_mt_ci.py', text)
        self.assertIn('GSIM_MT_MODE=on', text)


if __name__=='__main__':
    unittest.main(verbosity=2)
