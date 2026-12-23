from types import SimpleNamespace
import pytest
from env.funcov.py.ifu.cacheable_pipeline_funcov import _read_req_field


@pytest.mark.parametrize("index,offset,expected", [
    (0, None, None), (1, None, None), (0, 31, 32), (1, 31, 32),
])
def test_size_uses_only_full_width_native_offset(index, offset, expected):
    path = f"Frontend_top.Frontend.inner_icache.mainPipe.s1_maybeRvcAlignInfo_takenCfiOffset_{index}"

    def poison_reader(_dut, _names):
        raise AssertionError("size must not consult the unreliable short alias")

    recorder = SimpleNamespace(
        env=SimpleNamespace(dut=object()),
        _try_read_dut_signal=lambda _dut, name: offset if name == path else None,
        _read_first_dut_signal=poison_reader,
    )
    assert _read_req_field(recorder, index, "size") == expected
