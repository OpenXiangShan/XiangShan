#!/usr/bin/env python3
"""Build a standalone HTML browser for one ChiselMap export prefix."""
import argparse
import csv
import json
from pathlib import Path


LABELS = {
    "PCRobBlock": ("ROB 阻塞", "头部 entry 等待写回的累计周期", "周期"),
    "PCRobUopBlock": ("Uop 阻塞", "当前 V3 与 ROB 阻塞使用相同判定", "周期"),
    "PCLatency": ("指令延迟", "代表槽位的累计驻留时间，允许重叠", "周期"),
    "PC": ("提交计数", "压缩 ROB 代表槽位的提交次数", "次"),
    "PCRobHead": ("队头提交", "首个提交 entry 的代表 PC 次数", "次"),
}


def load_tables(prefix):
    """Keep every source column; decimal strings retain full uint64 precision."""
    tables = []
    # Avoid glob metacharacters in user-provided filenames and keep warmup separate.
    for file in sorted(prefix.parent.iterdir()):
        if not file.is_file() or not file.name.startswith(prefix.name + ".") or file.suffix != ".csv":
            continue
        name = file.name[len(prefix.name) + 1:-4]
        if "." in name:  # A different export prefix, e.g. PREFIX.warmup.TABLE.csv.
            continue
        with file.open(encoding="utf-8", newline="") as stream:
            reader = csv.DictReader(stream)
            columns = reader.fieldnames or []
            rows = list(reader)
        if not columns:
            continue
        values = [key for key in columns if key.startswith("value")]
        if not values:
            continue
        metric = "value_total" if "value_total" in columns else values[0]
        for row in rows:
            if None in row or any(row[key] is None for key in columns):
                raise ValueError(f"Malformed CSV row in {file.name}")
            for key in values:
                row[key] = str(int(row[key]))
        hart, separator, kind = name.partition("_")
        if not hart.startswith("hart") or not hart[4:].isdigit() or not separator:
            hart, kind = "all", name
        label, description, unit = LABELS.get(kind, (kind, "按 key 聚合的计数", ""))
        tables.append({
            "name": name, "file": file.name, "hart": hart, "kind": kind,
            "label": label, "description": description, "unit": unit,
            "columns": columns, "metric": metric, "rows": rows,
            "total": str(sum(int(row[metric]) for row in rows)),
        })
    if not tables:
        raise ValueError(f"No ChiselMap CSV files for {prefix}")
    order = list(LABELS)
    return sorted(tables, key=lambda table: (
        table["hart"], order.index(table["kind"]) if table["kind"] in order else len(order), table["name"]))


def render(prefix, output=None):
    tables = load_tables(prefix)
    # '<' must never terminate the enclosing script element, even in a CSV key.
    payload = json.dumps({"prefix": prefix.name, "tables": tables}, ensure_ascii=False).replace("<", "\\u003c")
    template = Path(__file__).with_suffix(".html").read_text(encoding="utf-8")
    page = template.replace("__CHISELMAP_DATA__", payload)
    output = output or Path(str(prefix) + ".html")
    output.write_text(page, encoding="utf-8")
    return output


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("prefix", type=Path, help="same prefix as --chiselmap-prefix")
    parser.add_argument("--output", type=Path, help="output HTML (default: PREFIX.html)")
    args = parser.parse_args()
    try:
        print(f"ChiselMap HTML: {render(args.prefix, args.output)}")
    except (OSError, ValueError) as error:
        parser.exit(1, f"ChiselMap report: {error}\n")


if __name__ == "__main__":
    main()
