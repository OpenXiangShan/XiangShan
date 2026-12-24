from types import SimpleNamespace

import pytest
from env.runtime.dut_factory import _install_vcs_vpi_name_adapter
from env.support.ftq_write_identity import _POINTER_INPUTS, ftq_write_flag, read_ftq_write_flag

@pytest.mark.parametrize('s3,s2,expected',[(0,0,(0,11)),(0,1,(1,22)),(1,0,(1,33)),(1,1,(1,33))])
def test_prediction_pointer_priority(s3,s2,expected):
    values=dict(s3_override=s3,s2_override=s2,bpu_flag=0,bpu_value=11,s2_flag=1-s3,s2_value=22,s3_flag=1,s3_value=33)
    source={_POINTER_INPUTS[k]:v for k,v in values.items()}
    assert ftq_write_flag(source.get, expected[1])==expected[0]

def test_missing_or_inconsistent_identity_fails_closed():
    assert ftq_write_flag(lambda p: None,1) is None
    values={_POINTER_INPUTS[k]:v for k,v in dict(s3_override=0,s2_override=0,bpu_flag=1,bpu_value=3).items()}
    assert ftq_write_flag(values.get,4) is None
    values[_POINTER_INPUTS['bpu_flag']]=2
    assert ftq_write_flag(values.get,3) is None


@pytest.mark.parametrize('simulator', ['verilator', 'vcs'])
@pytest.mark.parametrize('s3,s2,source', [(0, 0, 'bpuPtr_ptrs_0'), (0, 1, 'io_fromBpu_s2FtqPtr'), (1, 0, 'io_fromBpu_s3FtqPtr')])
def test_reads_native_ftq_pointer_paths(monkeypatch, simulator, s3, s2, source):
    monkeypatch.setenv('TB_FRONTEND_SIM', simulator)
    input_prefix = '' if simulator == 'verilator' else 'Frontend.'
    pointer_prefix = input_prefix
    if source == 'bpuPtr_ptrs_0':
        pointer_prefix = 'Frontend_top.Frontend.' if simulator == 'verilator' else 'Frontend.'
    values = {
        input_prefix + 'inner_ftq.io_fromBpu_prediction_bits_s3Override': SimpleNamespace(value=s3),
        input_prefix + 'inner_ftq.io_fromBpu_prediction_bits_s2Override': SimpleNamespace(value=s2),
        pointer_prefix + 'inner_ftq.' + source + '_flag': SimpleNamespace(value=1),
        pointer_prefix + 'inner_ftq.' + source + '_value': SimpleNamespace(value=11),
    }
    lookups = []

    def get_internal(name):
        lookups.append(name)
        return values.get(name)

    dut = SimpleNamespace(GetInternalSignal=get_internal)
    _install_vcs_vpi_name_adapter(dut)
    assert read_ftq_write_flag(dut, 11) == 1
    assert not any(name.startswith('inner_ftq.bpuPtr_ptrs_0_') for name in lookups)
