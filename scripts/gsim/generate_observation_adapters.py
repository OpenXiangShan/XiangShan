#!/usr/bin/env python3
import argparse
import re
from pathlib import Path


def generate(header, rtl_dir):
    declarations = set(re.findall(r"^void (\w+)\(([^\n]*)\);", header, re.MULTILINE))
    output = ["#include <cstdint>", ""]
    for name, arguments in sorted(declarations):
        if name.endswith("_constantinReader"):
            if arguments != "uint64_t& _0":
                raise ValueError(f"unsupported Constantin ABI: {name}({arguments})")
            reader = name.removesuffix("_constantinReader") + "_constantin_read"
            output.extend([
                f'extern "C" uint64_t {reader}();',
                f"void {name}({arguments}) {{ _0 = {reader}(); }}",
                "",
            ])
        elif name.endswith("Writer"):
            verilog = (rtl_dir / f"{name}.v").read_text()
            match = re.search(r'import "DPI-C" function void (\w+)\s*\((.*?)\);', verilog, re.DOTALL)
            if not match:
                raise ValueError(f"missing writer DPI declaration: {name}")
            writer, parameters = match.groups()
            columns = re.findall(r"input longint (\w+)", parameters)
            if not columns or columns[-1] != "stamp":
                raise ValueError(f"unsupported writer timestamp: {name}")
            columns = columns[:-1]
            types = [argument.strip() for argument in arguments.split(",")]
            if len(types) != len(columns) + 4 or types[:4] != ["const char* _0", "uint8_t _1", "uint8_t _2", "uint64_t _3"]:
                raise ValueError(f"unsupported writer ABI: {name}({arguments})")
            ports = re.findall(r"input(?:\s+\[[^\]]+\])?\s+(data_\w+)", verilog)
            if ports != [f"data_{column}" for column in columns]:
                raise ValueError(f"unsupported packed writer columns: {name}")
            dpi_arguments = [f"uint64_t {column}" for column in columns] + ["uint64_t stamp", "char* site"]
            call_arguments = [f"static_cast<uint64_t>(_{index})" for index in reversed(range(4, len(types)))]
            call_arguments.extend(["_3", "const_cast<char*>(_0)"])
            output.extend([
                "#ifdef ENABLE_CHISEL_DB",
                f'extern "C" void {writer}({", ".join(dpi_arguments)});',
                "#endif",
                f"void {name}({arguments}) {{",
                "#ifdef ENABLE_CHISEL_DB",
                f"    if (_2 && !_1) {writer}({', '.join(call_arguments)});",
                "#endif",
                "}",
                "",
            ])
    return "\n".join(output)


def generate_database_writer(name, arguments, database_source):
    writer = name.removesuffix("Writer") + "_write"
    match = re.search(
        r'extern "C" void ' + re.escape(writer) + r'\s*\((.*?)\)\s*\{',
        database_source, re.DOTALL,
    )
    if not match:
        raise ValueError(f"missing generated database writer definition: {writer}")
    parameters = [part.strip() for part in match.group(1).split(",")]
    types = [part.strip() for part in arguments.split(",")]
    if (len(parameters) < 2 or parameters[-2:] != ["uint64_t stamp", "char *site"] or
            len(types) != len(parameters) + 2 or
            types[:4] != ["const char* _0", "uint8_t _1", "uint8_t _2", "uint64_t _3"] or
            any(not re.fullmatch(r"uint(?:8|16|32|64)_t _\d+", part) for part in types[4:]) or
            any(not re.fullmatch(r"uint64_t \w+", part) for part in parameters[:-2])):
        raise ValueError(f"unsupported generated database ABI: {name}({arguments})")
    call = [f"static_cast<uint64_t>(_{index})" for index in reversed(range(4, len(types)))]
    call.extend(["_3", "const_cast<char*>(_0)"])
    return "\n".join([
        "#ifdef ENABLE_CHISEL_DB",
        f'extern "C" void {writer}({", ".join(parameters)});',
        "#endif", f"void {name}({arguments}) {{", "#ifdef ENABLE_CHISEL_DB",
        f"    if (_2 && !_1) {writer}({', '.join(call)});", "#endif", "}", "",
    ])


def generate_tagged_trace_adapters(declarations):
    # GSIM calls the black-box module ABI; the runtime exports the DPI function ABI.
    signatures = {
        "GlobalSimNegedge_DPIC_Helper": "uint8_t _0, uint8_t _1",
        "CreateInstMeta_DPIC_Helper": "uint8_t _0, uint8_t _1, uint64_t& _2, uint64_t _3, uint64_t _4, uint64_t _5",
        "UpdateInstPos_DPIC_Helper": "uint8_t _0, uint8_t _1, uint64_t _2, uint64_t _3, uint64_t _4",
        "UpdateInstMeta_DPIC_Helper": "uint8_t _0, uint8_t _1, uint64_t _2, uint64_t _3, uint64_t _4, uint64_t _5",
        "CommitInstMeta_DPIC_Helper": "uint8_t _0, uint8_t _1, uint64_t _2, uint64_t _3, uint64_t _4",
    }
    present = {name: args for name, args in declarations if name.endswith("_DPIC_Helper")}
    for name, args in present.items():
        if name not in signatures or args != signatures[name]:
            raise ValueError(f"unsupported tagged trace ABI: {name}({args})")
    if not present:
        return ""
    calls = {
        "GlobalSimNegedge_DPIC_Helper": "if (!_0 && _1) globalSimNegedge();",
        "CreateInstMeta_DPIC_Helper": "_2 = (!_0 && _1) ? createInstMeta(_3, _4, _5) : 0;",
        "UpdateInstPos_DPIC_Helper": "if (!_0 && _1) updateInstPos(_2, _3, static_cast<InstPos>(_4));",
        "UpdateInstMeta_DPIC_Helper": "if (!_0 && _1) updateInstMeta(_2, _3, _4, _5);",
        "CommitInstMeta_DPIC_Helper": "if (!_0 && _1) commitInstMeta(_2, _3, _4);",
    }
    output = [
        '#include "perfCCT.h"',
        'extern "C" void globalSimNegedge();',
        'extern "C" uint64_t createInstMeta(uint64_t, uint64_t, uint64_t);',
        'extern "C" void updateInstPos(uint64_t, uint64_t, InstPos);',
        'extern "C" void updateInstMeta(uint64_t, uint64_t, uint64_t, uint64_t);',
        'extern "C" void commitInstMeta(uint64_t, uint64_t, uint64_t);',
    ]
    for name, args in sorted(present.items()):
        output.append(f"void {name}({args}) {{ {calls[name]} }}")
    return "\n".join(output) + "\n"


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--header", type=Path, required=True)
    parser.add_argument("--rtl-dir", type=Path)
    parser.add_argument("--writer-source", type=Path)
    parser.add_argument("--perf-cct-source", type=Path)
    parser.add_argument("--perf-cct-header", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.writer_source:
        declarations = set(re.findall(r"^void (\w+)\(([^\n]*)\);", args.header.read_text(), re.MULTILINE))
        reader_body = ["#include <cstdint>", ""]
        for name, arguments in sorted(declarations):
            if name.endswith("_constantinReader"):
                if arguments != "uint64_t& _0":
                    raise ValueError(f"unsupported Constantin ABI: {name}({arguments})")
                reader = name.removesuffix("_constantinReader") + "_constantin_read"
                reader_body.extend([
                    f'extern "C" uint64_t {reader}();',
                    f"void {name}({arguments}) {{ _0 = {reader}(); }}",
                    "",
                ])
        writer_source = args.writer_source.read_text()
        writer_names = {name for name, _ in declarations if name.endswith("Writer")}
        writer_blocks = []
        for match in re.finditer(
            r'extern "C" void (\w+)_write\([^;]+;\nvoid (\w+Writer)\([^}]+\}\n',
            writer_source,
            re.DOTALL,
        ):
            if match.group(2) in writer_names:
                block = match.group(0)
                declaration, function = block.split(";\n", 1)
                signature, body = function.split("{", 1)
                # Database-off builds still need the model callback ABI, but no DPI writer.
                writer_blocks.append(
                    "#ifdef ENABLE_CHISEL_DB\n" + declaration + ";\n#endif\n" +
                    signature + "{\n#ifdef ENABLE_CHISEL_DB\n" + body.rsplit("}", 1)[0] +
                    "#endif\n}\n"
                )
        covered = {
            name for block in writer_blocks
            for name in re.findall(r"void (\w+Writer)\(", block)
        }
        missing = writer_names - covered
        if missing:
            # New DB-enabled tables need not be listed in the legacy template snapshot.
            database_path = args.header.resolve().parents[2] / "chisel_db.cpp"
            database_source = database_path.read_text()
            signatures = dict(declarations)
            writer_blocks.extend(generate_database_writer(name, signatures[name], database_source)
                                 for name in sorted(missing))
        body = "\n".join(reader_body) + "\n" + "\n".join(writer_blocks)
    else:
        if args.rtl_dir is None:
            raise ValueError("--rtl-dir or --writer-source is required")
        body = generate(args.header.read_text(), args.rtl_dir)
    body += "\n" + generate_tagged_trace_adapters(set(re.findall(r"^void (\w+)\(([^\n]*)\);", args.header.read_text(), re.MULTILINE)))
    # TaggedTrace adapters use the exact runtime declarations, never a stub implementation.
    declarations = set(re.findall(r"^void (\w+)\(([^\n]*)\);", args.header.read_text(), re.MULTILINE))
    if any(name.endswith("_DPIC_Helper") for name, _ in declarations):
        runtime_source = args.perf_cct_source or args.header.resolve().parents[2] / "perfCCT.cpp"
        runtime_header = args.perf_cct_header or args.header.resolve().parents[2] / "perfCCT.h"
        runtime = runtime_source.read_text()
        if "enum InstPos" not in runtime_header.read_text():
            raise ValueError("missing PerfCCT InstPos declaration")
        for name, _ in declarations:
            if name.endswith("_DPIC_Helper"):
                function = name.removesuffix("_DPIC_Helper")
                function = function[0].lower() + function[1:]
                if not re.search(r"\b" + re.escape(function) + r"\s*\(", runtime):
                    raise ValueError(f"missing PerfCCT runtime implementation: {function}")
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(body)
    print(f"Generated {args.output}")


if __name__ == "__main__":
    main()
