"""Check the SV definitions referenced by testpoint rows."""

import re
from functools import cache
from pathlib import Path

_ROOT = Path(__file__).resolve().parents[3]


@cache
def _sv_groups(filename):
    root = _ROOT / "env/funcov/sv"
    source = (root / filename).read_text()
    bindings = (root / "zz_frontend_funcov_bind.sv").read_text()
    hub = bindings.partition("endmodule")[0] if "bind Frontend frontend_funcov_hub" in bindings else ""
    groups = {}
    for module, body in re.findall(r"\bmodule\s+(\w+)(.*?)\bendmodule\b", source, re.S):
        direct = re.search(rf"\bbind\s+\w+\s+{module}\b", bindings)
        if not direct and not re.search(rf"\b{module}\s+\w+\s*\(", hub):
            continue
        groups.update(re.findall(r"\bcovergroup\s+(\w+)(.*?)\bendgroup\b", body, re.S))
    return groups


def check_sv_mapping(coverage):
    refs = re.findall(r"sv-point:\s*([^;]+)", coverage)
    assert refs, coverage
    for ref in refs:
        match = re.fullmatch(r"(\w+\.sv):(\w+)\.(\w+)(?:\.(\w+))?", ref.strip())
        assert match, ref
        filename, group, point, name = match.groups()
        body = _sv_groups(filename).get(group)
        assert body, ref
        point_body = re.search(
            rf"\b{point}\s*:\s*(?:coverpoint|cross)\b(.*?)(?=\b\w+\s*:\s*(?:coverpoint|cross)\b|\Z)",
            body, re.S,
        )
        assert point_body, ref
        if name:
            assert re.search(rf"\bbins\s+{name}\b", point_body[1]), ref
