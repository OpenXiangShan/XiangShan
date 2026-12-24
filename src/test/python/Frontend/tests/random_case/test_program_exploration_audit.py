"""Check the translation layouts generated for executable programs."""
import copy

import pytest


@pytest.mark.parametrize('ordinal,pbmt,cacheable', [
    (0, 0, (True, True)),
    (1, 0, (False, False)),
    (2, 1, (True, True)),
    (3, 2, (True, True)),
    (4, 0, (True, False)),
    (5, 0, (False, True)),
])
def test_translation_family_actual_builder_keeps_narrow_executable_domain(ordinal, pbmt, cacheable):
    from types import SimpleNamespace
    from .translation_timing import build_translation_scenario
    scenario=SimpleNamespace(scenario_id=f'offline-{ordinal}',ordinal=ordinal,
      parameters={'translation':{'schema_version':1,'randomizer_seed':7,'ordinal':0}})
    result=build_translation_scenario(scenario,bytes(8192))
    assert result.s1_pte.pbmt == pbmt
    assert tuple(entry.config.cacheable for entry in result.pma_entries) == cacheable
    assert result.mode=='sv39' and result.stage2_mode is None
    assert result.priv_virt==0 and result.s2xlate==0 and result.s1_pte.level==0
    assert result.s1_pf==result.s1_af==result.s2_gpf==result.s2_gaf==0
    assert result.s1_sector_lanes==() and result.permission_probes==()
    assert result.expected_result=='normal'
