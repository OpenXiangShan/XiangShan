"""Stage an offline compilation unit without rewriting the tracked coverage sources."""
from pathlib import Path
import argparse
import hashlib
import textwrap

ROOT = Path(__file__).resolve().parents[1]
SV = ROOT / "env/funcov/sv"
SOURCE = SV / "ibuffer_delivery_funcov.sv"
# The template depends on r2's beat_t, lane payload layout and clean semantics.
SOURCE_SHA = "a3a7b61b11b1627a7877e0e8dcfaf5bea606d61e18019a88261f54b3341424da"
BIND_SHA = "9ec47f8db728332342cc7865b8700d755c1b6842b7a8192c0b95dc35efb847fb"
GROUP = "  covergroup frontend_vtype_cg @(posedge clock);"
EXPRESSIONS = (
    "(|(cf_active & cf_ordinary & before_multiple_vsets & cfg_diff_prev))",
    "(|(cf_active & cf_ordinary & ~before_multiple_vsets &\n        {8{have_prior_vset_update}} & cfg_diff_prev))",
)


def stage(out: Path, *, controls=False):
    if hashlib.sha256((SV / "zz_frontend_funcov_bind.sv").read_bytes()).hexdigest() != BIND_SHA:
        raise ValueError("unexpected VType binding, review metadata and flush paths")
    data = SOURCE.read_bytes()
    if hashlib.sha256(data).hexdigest() != SOURCE_SHA:
        raise ValueError("unexpected r2 coverage source, review layout before staging")
    source = data.decode()
    injected = (ROOT / "tests/sv/vtype_focus.svh").read_text()
    if controls:
        injected += (ROOT / "tests/sv/vtype_focus_controls.svh").read_text()
    for bit, old in enumerate(EXPRESSIONS):
        if source.count(old) != 1:
            raise ValueError("expected one original coverage expression")
        source = source.replace(old, f"(focus_hit[{bit}])")
    if source.count(GROUP) != 1:
        raise ValueError("expected one VType group")
    source = source.replace(GROUP, textwrap.indent(injected, "  ") + "\n" + GROUP)
    out.mkdir(parents=True, exist_ok=False)
    staged = out / "vtype_focus_candidate.sv"
    staged.write_text(source)
    if not controls:
        # Replace exactly one file in its original order. Keep the existing
        # bind and all other groups. This is not a canonical build manifest.
        files = [staged.resolve() if path == SOURCE else path for path in sorted(SV.rglob("*.sv"))]
        (out / "focus.f").write_text("".join(f"{path}\n" for path in files))
    return staged


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("new_directory", type=Path)
    parser.add_argument("--controls", action="store_true")
    args = parser.parse_args()
    print(stage(args.new_directory, controls=args.controls))
