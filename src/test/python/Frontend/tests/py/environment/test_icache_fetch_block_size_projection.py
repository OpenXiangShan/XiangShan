"""Preserve the actual six-bit size; a wrap or toggle alias is not evidence."""

import pytest

from env.support.ifu_native_aliases import read_icache_fetch_block_size


_PREFIX = "Frontend_top.Frontend.inner_icache.mainPipe."


@pytest.mark.parametrize("index,offset,size", [(0, 0, 1), (0, 14, 15), (0, 31, 32), (1, 0, 1), (1, 31, 32)])
def test_six_bit_size_matches_emitted_rtl_without_truncation(index, offset, size):
    path = _PREFIX + f"s1_maybeRvcAlignInfo_takenCfiOffset_{index}"
    projection = read_icache_fetch_block_size({path: offset}.get, index)
    assert projection.value == size
    assert projection.source_values == {path: offset}


@pytest.mark.parametrize("value", [None, -1, 32])
def test_missing_or_out_of_range_source_is_not_synthesized(value):
    assert read_icache_fetch_block_size(lambda _path: value, 0) is None


def test_shadow_offset_alone_is_unavailable():
    shadow = _PREFIX + "__Vtogcov__s1_maybeRvcAlignInfo_takenCfiOffset_0"
    assert read_icache_fetch_block_size({shadow: 31}.get, 0) is None


@pytest.mark.parametrize("index", [-1, 2])
def test_nonexistent_fetch_block_is_rejected(index):
    with pytest.raises(ValueError):
        read_icache_fetch_block_size(lambda _: 0, index)
