"""VCS behavioral checks for SV samplers; these are not DUT coverage evidence."""

from __future__ import annotations

import re
import shutil
import subprocess
from pathlib import Path

import pytest


_SV = Path(__file__).resolve().parents[3] / "env" / "funcov" / "sv"
_MODULES = (
    ("nc", "nc_fetch_funcov.sv"),
    ("atp", "address_translation_permission_funcov.sv"),
    ("mmio", "mmio_fetch_funcov.sv"),
)

_SCENARIOS = {
    "nc_entry_state_and_address": """
      nc_s2_valid = 1; nc_s2_req_is_uncache = 1; nc_s2_use_uncache = 1;
      nc_s2_pbmt_0 = 1; nc_uncache_input_valid = 1; nc_uncache_input_ready = 1;
      tick();
      nc_uncache_input_valid = 0; nc_entry_state = 2;
      nc_entry_req_addr = 47'h3; nc_tl_d_valid = 1;
      nc_tl_d_data = 64'h0013_0000_0000_0000;
      #1;
      assert (nc.entry_wait_resp && nc.beat_tail_request && !nc.page_tail_request)
        else $fatal(1, "entry RefillResp and half-word beat tail were not recognized");
      tick();
      assert (nc.nc_fetch_cg.NC_cross_8b_rvi_cp.get_inst_coverage() == 100)
        else $fatal(1, "cross-8B RVI response was not sampled");
      nc_tl_d_valid = 0; nc_entry_state = 1; nc_entry_resending = 1; nc_tl_a_valid = 1;
      tick();
      nc_tl_a_valid = 0; nc_uncache_resp_valid = 1;
      nc_to_ibuffer_valid = 1; nc_to_ibuffer_ready = 1; nc_to_ibuffer_enq = 1;
      tick();
      assert (nc.nc_fetch_cg.NC_cross_8b_second_request_cp.get_inst_coverage() == 100 &&
              nc.nc_fetch_cg.NC_cross_8b_complete_delivery_cp.get_inst_coverage() == 100)
        else $fatal(1, "cross-8B history did not reach second request and delivery");
      nc_entry_req_addr = 47'h7ff; nc_entry_state = 3;
      #1;
      assert (nc.page_tail_request && !nc.entry_wait_resp)
        else $fatal(1, "page tail or SendResp was misclassified");
      nc_entry_req_addr = 47'h7fe;
      #1;
      assert (!nc.page_tail_request && !nc.beat_tail_request)
        else $fatal(1, "non-tail address was classified as a tail");
    """,
    "nc_send_req_handshake": """
      nc_s2_valid = 1; nc_s2_req_is_uncache = 1; nc_s2_use_uncache = 1;
      nc_s2_pbmt_0 = 1; nc_uncache_input_valid = 1; nc_uncache_input_ready = 1;
      tick();
      nc_uncache_input_valid = 0; nc_uncache_input_ready = 0;
      nc_uncache_state = 2; nc_tl_a_valid = 0;
      tick();
      assert (nc.nc_fetch_cg.NC_send_req_ready_cp.get_inst_coverage() == 100)
        else $fatal(1, "SEND_REQ input handshake incorrectly required later TL-A valid");
    """,
    "pmp_pma_permission_sources": """
      atp_itlb_req_valid = 1; atp_io_tlbCsr_priv_imode = 1;
      atp_pmp_addr_0 = 48'h8000_0040; atp_pmp_addr_1 = atp_pmp_addr_0;
      atp_pmp_cfg_a[1:0] = 3; atp_pmp_cfg_x[0] = 1;
      atp_pmp_addr[45:0] = 46'h2000_0000; atp_pmp_mask[47:0] = 48'hfff;
      atp_pma_cfg_a[1:0] = 3; atp_pma_cfg_c[0] = 1;
      atp_pma_addr[45:0] = 46'h2000_0000; atp_pma_mask[47:0] = 48'hfff;
      #1;
      assert (atp.atp_pmp0_allow && atp.atp_pmp1_allow && !atp.atp_pma0_allow)
        else $fatal(1, "PMA deny contaminated independent PMP permission");
      tick();
      assert (atp.atp_cov.ATP_cacheable_pma_only_deny_cp.get_inst_coverage() == 100 &&
              atp.atp_cov.ATP_cacheable_pmp_pma_both_deny_cp.get_inst_coverage() == 0)
        else $fatal(1, "PMA-only denial was not distinguished from both-deny");
      atp_itlb_resp_pbmt = 1;
      tick();
      assert (atp.atp_cov.ATP_uncache_pma_only_deny_cp.get_inst_coverage() == 100)
        else $fatal(1, "uncache PMA-only denial was not sampled");
      atp_pmp_cfg_x[0] = 0;
      #1;
      assert (!atp.atp_pmp0_allow && !atp.atp_pmp1_allow)
        else $fatal(1, "S-mode PMP execute denial was ignored");
      atp_io_tlbCsr_priv_imode = 3;
      #1;
      assert (atp.atp_pmp0_allow && atp.atp_pmp1_allow)
        else $fatal(1, "unlocked M-mode PMP bypass was lost");
      atp_pmp_cfg_l[0] = 1;
      #1;
      assert (!atp.atp_pmp0_allow && !atp.atp_pmp1_allow)
        else $fatal(1, "locked M-mode PMP denial was bypassed");
    """,
    "napot_last_halfword": """
      atp_itlb_req_valid = 1; atp_pmp_cfg_a[1:0] = 3; atp_pmp_cfg_x[0] = 1;
      atp_pmp_addr[45:0] = 46'h2000_0000; atp_pmp_mask[47:0] = 48'hfff;
      atp_pmp_addr_0 = 48'h8000_0000;
      tick();
      atp_pmp_addr_0 = 48'h8000_0040;
      tick();
      assert (!atp.atp_napot_upper_boundary)
        else $fatal(1, "interior address was classified as upper boundary");
      atp_pmp_addr_0 = 48'h8000_0ffe;
      #1;
      assert (atp.atp_napot_upper_boundary)
        else $fatal(1, "last aligned halfword was not recognized as NAPOT upper boundary");
      tick();
      assert (atp.atp_cov.ATP_napot_boundary_cp.get_inst_coverage() == 100)
        else $fatal(1, "NAPOT lower/interior/upper bins were not all sampled");
    """,
    "bare_boundary_legal_rvc": """
      atp_boundary_imode = 1; atp_boundary_request_fire = 1;
      atp_boundary_request_fullva = 64'h0000_ffff_ffff_fffe;
      tick();
      atp_boundary_request_fire = 0; atp_boundary_translation_valid = 1;
      atp_boundary_translation_pc = 51'h0_ffff_ffff_fffe;
      atp_boundary_pmp_execute_allowed = 1;
      tick();
      atp_boundary_translation_valid = 0; atp_boundary_ifu_s1_fire = 1;
      atp_boundary_ifu_block_valid = 1;
      atp_boundary_ifu_block_pc[0] = 51'h0_ffff_ffff_fffe;
      atp_boundary_ifu_block_size[0] = 1;
      atp_boundary_ifu_block_data[0][511:496] = 16'ha001;
      #1;
      assert (atp.atp_bare_legal_boundary)
        else $fatal(1, "known legal C.J at the final halfword was rejected");
      tick();
      assert (atp.atp_cov.ATP_bare_legal_boundary_cp.get_inst_coverage() == 100)
        else $fatal(1, "legal bare boundary was not sampled");
      atp_boundary_ifu_block_data[0][511:496] = 16'h0000;
      #1;
      assert (!atp.atp_bare_legal_boundary)
        else $fatal(1, "illegal zero RVC was accepted as a legal witness");
      atp_boundary_ifu_block_data[0][511:496] = 16'h0013;
      #1;
      assert (!atp.atp_bare_legal_boundary)
        else $fatal(1, "incomplete RVI was accepted as a legal RVC witness");
    """,
    "mmio_redirect_stalled_entry": """
      mmio_s2_valid = 1; mmio_s2_pmp_mmio_0 = 1;
      mmio_uncache_state = 3; mmio_entry_state = 1;
      mmio_tl_a_valid = 1; mmio_tl_a_ready = 0; mmio_backend_redirect = 1;
      tick();
      assert (mmio.mmio_fetch_cg.MMIO_redirect_in_send_req_cp.get_inst_coverage() == 100)
        else $fatal(1, "entry RefillReq redirect incorrectly required outer SEND_REQ");
    """,
    "mmio_first_instruction_bypasses_commit_wait": """
      mmio_s2_valid = 1; mmio_s2_pmp_mmio_0 = 1;
      mmio_is_first_instr = 1; mmio_uncache_state = 1;
      tick();
      mmio_uncache_state = 2; mmio_uncache_input_valid = 0;
      tick();
      assert (mmio.mmio_fetch_cg.MMIO_first_instruction_direct_send_cp.get_inst_coverage() == 100)
        else $fatal(1, "first-instruction transition incorrectly required stale input valid");
    """,
}


@pytest.fixture(scope="module")
def sampler_simulator(tmp_path_factory):
    vcs = shutil.which("vcs")
    if vcs is None:
        pytest.skip("requires VCS on PATH and a working simulation/coverage license")
    work = tmp_path_factory.mktemp("sv_funcov_regression")
    declarations = []
    instances = []
    for prefix, filename in _MODULES:
        source = (_SV / filename).read_text()
        module = re.search(r"^module\s+(\w+)", source).group(1)
        header = source[:source.index("\n);")]
        ports = re.findall(r"input\s+logic\s*((?:\[[^\]]+\]\s*)*)(\w+)\s*(?:,|\n|$)", header)
        connections = []
        for width, name in ports:
            signal = name if name in {"clock", "reset"} else f"{prefix}_{name}"
            if name not in {"clock", "reset"}:
                declarations.append(f"  logic {width} {signal} = '0;")
            connections.append(f".{name}({signal})")
        instances.append(f"  {module} {prefix}({', '.join(connections)});")
    branches = "\n".join(
        f'    if (scenario == "{name}") begin\n{body}\n    end'
        for name, body in _SCENARIOS.items()
    )
    bench = work / "sampler_tb.sv"
    bench.write_text(
        "module sampler_tb;\n"
        "  localparam BOUNDARY_PC_BITS=51, BOUNDARY_FTQ_BITS=6;\n"
        "  logic clock=0, reset=1; string scenario;\n"
        + "\n".join(declarations + instances)
        + "\n  task tick(); #5; clock=1; #5; clock=0; #1; endtask\n"
        "  initial begin\n"
        '    if (!$value$plusargs("CASE=%s", scenario)) $fatal(1, "missing CASE");\n'
        "    tick(); tick(); reset=0;\n"
        + branches
        + '\n    $display("SAMPLER_PASS %s", scenario); $finish;\n  end\nendmodule\n'
    )
    result = subprocess.run(
        [vcs, "-full64", "-sverilog", "-top", "sampler_tb", "-o", "simv",
         *[str(_SV / filename) for _, filename in _MODULES], str(bench)],
        cwd=work, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=180,
    )
    (work / "compile.log").write_text(result.stdout)
    assert result.returncode == 0, result.stdout
    return work


@pytest.mark.parametrize("scenario", _SCENARIOS)
def test_sv_functional_coverage_sampler(sampler_simulator, scenario):
    work = sampler_simulator
    result = subprocess.run(
        [str(work / "simv"), f"+CASE={scenario}"],
        cwd=work, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=30,
    )
    (work / f"{scenario}.log").write_text(result.stdout)
    assert result.returncode == 0, result.stdout
    assert f"SAMPLER_PASS {scenario}" in result.stdout, result.stdout
