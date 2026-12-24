from __future__ import annotations

from . import campaign_status as campaign_runner


def test_campaign_aggregate_separates_case_failures_from_post_run_gates() -> None:
    for qualified, gate_exit, status in (
        ([True, True], 0, "pass"),
        ([True], 0, "fail"),
        ([True, False], 0, "fail"),
        ([True, True], 1, "fail"),
        ([True, False], 1, "fail"),
    ):
        campaign = {"post_run_gates": []}
        case_failures = campaign_runner._update_case_execution_summary(
            campaign,
            planned_case_count=2,
            executed=[{"qualification_pass": ok} for ok in qualified],
        )
        campaign_runner._record_post_run_gate(campaign, gate_id="baseline_audit", exit_code=gate_exit)
        assert case_failures == qualified.count(False)
        assert campaign["execution"] == {
            "planned_case_count": 2,
            "executed_case_count": len(qualified),
            "qualified_case_count": sum(qualified),
            "case_failure_count": case_failures,
            "complete": len(qualified) == 2,
        }
        assert campaign_runner._finalize_campaign_status(campaign) == case_failures + gate_exit
        assert campaign["case_failure_count"] == case_failures
        assert campaign["post_run_gate_failure_count"] == gate_exit
        assert campaign["status"] == status, (qualified, gate_exit)
