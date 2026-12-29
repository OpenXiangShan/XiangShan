#!/usr/bin/env python3
"""Check structural RTL equivalence between two generated Verilog directories.

Verifies identical module sets (allowing dedup-suffix shifts like `DelayN_152` <-> `DelayN_151`
with identical bodies), exact port lists, and token-level body equivalence allowing only a
1-to-1 bijection on locally declared `wire` names.
"""

from __future__ import annotations

import re
import sys
from collections import defaultdict
from pathlib import Path

MOD_HDR = re.compile(r"(?m)^(\s*module\s+)([A-Za-z0-9_$]+)(\b.*?\);)", re.S)
WIRE_DECL = re.compile(r"^\s*wire\s+(?:signed\s+)?(?:\[[^\]]+\]\s+)?([A-Za-z_$][A-Za-z0-9_$]*)\b")
TOKEN = re.compile(
    r"(?P<ident>\\[^\s]+|`?[A-Za-z_$][A-Za-z0-9_$]*)"
    r"|(?P<other>\d+'[sS]?[bBoOdDhH][0-9a-fA-FxXzZ_?]+|'[01xXzZ]|\"(?:\\.|[^\"\\])*\"|\S)"
)


def rtl_files(d: Path) -> list[str]:
    fl = d / ("rtl.f" if (d / "rtl.f").is_file() else "filelist.f")
    return sorted(
        s.removeprefix("./")
        for s in (l.strip() for l in fl.read_text(encoding="utf-8").splitlines())
        if s and not s.startswith("+") and not s.removeprefix("./").startswith("verification/")
    )


def normalize(text: str) -> str:
    lines = [re.sub(r"//.*", "", l).rstrip() for l in re.sub(r"/\*.*?\*/", "", text, flags=re.S).splitlines()]
    lines = [l for l in lines if l.strip()]
    for i, l in enumerate(lines):
        if re.match(r"^\s*module\s+", l):
            lines = lines[i:]
            break
    out, skip = [], 0
    for l in lines:
        s = l.strip()
        if skip:
            skip += s.startswith(("`ifdef", "`ifndef")) - s.startswith("`endif")
        elif re.match(r"^`ifdef\s+(ENABLE_INITIAL_REG_|ENABLE_INITIAL_MEM_|RANDOMIZE)\b", s):
            skip = 1
        else:
            out.append(l)
    return "\n".join(out)


def equiv_module(na: str, nb: str, mod_map: dict[str, str]) -> str | None:
    ma, mb = MOD_HDR.search(na), MOD_HDR.search(nb)
    if not ma or not mb:
        return "missing module header" if na != nb else None
    pa = [re.sub(r"\s+", " ", l.strip().rstrip(",")) for l in ma.group(0).splitlines()[1:-1] if l.strip()]
    pb = [re.sub(r"\s+", " ", l.strip().rstrip(",")) for l in mb.group(0).splitlines()[1:-1] if l.strip()]
    if pa != pb:
        return f"port mismatch ({len(pa)} vs {len(pb)})"

    ba, bb = na[ma.end() :], nb[mb.end() :]
    wa = {m.group(1) for l in ba.splitlines() if (m := WIRE_DECL.match(l))}
    wb = {m.group(1) for l in bb.splitlines() if (m := WIRE_DECL.match(l))}
    ta, tb = list(TOKEN.finditer(ba)), list(TOKEN.finditer(bb))
    if len(ta) != len(tb):
        return f"token count mismatch ({len(ta)} vs {len(tb)})"

    a2b, b2a = {}, {}
    for idx, (xa, xb) in enumerate(zip(ta, tb)):
        va, vb = xa.group(0), xb.group(0)
        if xa.lastgroup != xb.lastgroup:
            return f"token #{idx} kind mismatch: {va!r} vs {vb!r}"
        if xa.lastgroup != "ident":
            if va != vb:
                return f"token #{idx} mismatch: {va!r} vs {vb!r}"
        elif mod_map.get(va) == vb:
            continue
        elif va in wa and vb in wb:
            if a2b.setdefault(va, vb) != vb or b2a.setdefault(vb, va) != va:
                return f"token #{idx} wire bijection conflict: {va!r} vs {vb!r}"
        elif va != vb:
            return f"token #{idx} identifier mismatch: {va!r} vs {vb!r}"
    return None


def main() -> int:
    if len(sys.argv) != 3:
        sys.exit(f"Usage: {sys.argv[0]} <rtl_dir_a> <rtl_dir_b>")
    da, db = Path(sys.argv[1]), Path(sys.argv[2])
    fa, fb = rtl_files(da), rtl_files(db)
    sa, sb = set(fa), set(fb)
    if len(fa) != len(fb):
        sys.exit(f"FAIL: file count {len(fa)} vs {len(fb)} (only A: {sorted(sa - sb)[:10]}, only B: {sorted(sb - sa)[:10]})")

    only_a, only_b = sorted(sa - sb), sorted(sb - sa)
    norm_a, norm_b, diff_common, exact = {}, {}, [], 0
    for f in sorted(sa & sb):
        ba, bb = (da / f).read_bytes(), (db / f).read_bytes()
        if ba == bb or (na := normalize(ba.decode())) == (nb := normalize(bb.decode())):
            exact += 1
        else:
            norm_a[f], norm_b[f] = na, nb
            diff_common.append(f)
    for f in only_a:
        norm_a[f] = normalize((da / f).read_text(encoding="utf-8"))
    for f in only_b:
        norm_b[f] = normalize((db / f).read_text(encoding="utf-8"))

    # Pair dedup-suffix-shifted modules (e.g. DelayN_152 <-> DelayN_151) with identical bodies.
    stem = lambda fn: re.sub(r"_\d+$", "", Path(fn).stem)
    canon = lambda s: MOD_HDR.sub(r"\1__SELF__\3", s, count=1)
    shifted = {stem(f) for f in only_a + only_b}
    by_b: dict[tuple[str, str], list[str]] = defaultdict(list)
    for f in only_b + [x for x in diff_common if stem(x) in shifted]:
        by_b[(stem(f), canon(norm_b[f]))].append(f)
    mod_map, paired_a, paired_b = {}, set(), set()
    for f in sorted(only_a + [x for x in diff_common if stem(x) in shifted]):
        if cands := by_b.get((stem(f), canon(norm_a[f]))):
            g = cands.pop(0)
            paired_a.add(f)
            paired_b.add(g)
            if f != g:
                mod_map[Path(f).stem] = Path(g).stem

    if set(only_a) - paired_a or set(only_b) - paired_b:
        sys.exit(f"FAIL: unmatched modules A={sorted(set(only_a) - paired_a)[:10]} B={sorted(set(only_b) - paired_b)[:10]}")

    fails = [
        f"{f}: {err}"
        for f in diff_common
        if not (f in paired_a and f in paired_b) and (err := equiv_module(norm_a[f], norm_b[f], mod_map))
    ]
    if fails:
        sys.exit("FAIL:\n  " + "\n  ".join(fails[:30]))
    print(f"PASS: {len(fa)} RTL modules strictly equivalent ({exact} identical, {len(mod_map)} suffix-shifted).")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
