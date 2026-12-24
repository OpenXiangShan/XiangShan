from env.funcov.py.ifu import mmio_nc_owner_funcov as owner


class _Recorder:
    def __init__(self, signals=None):
        self.signals = {} if signals is None else dict(signals)

    def _read_first_dut_signal(self, _dut, names):
        return next((self.signals[name] for name in names if name in self.signals), None)


def test_snapshot_resolves_v3_tilelink_user_attribute_names():
    recorder = _Recorder(
        {
            "auto_inner_instrUncache_client_out_a_bits_user_memBackType_MM": 1,
            "auto_inner_instrUncache_client_out_a_bits_user_memPageType_NC": 0,
        }
    )
    snapshot = owner._snapshot(recorder, object())
    assert snapshot["tl_a_mem_back_type_mm"] == 1
    assert snapshot["tl_a_mem_page_type_nc"] == 0
