"""The review report's JSON Schema: it is a valid draft 2020-12 schema, the
kernel's golden reports validate against it, a report with its run carries
the review it posts, and an incomplete one the shortfalls that make it."""

import json
from pathlib import Path
from typing import cast

import pytest
from jsonschema import Draft202012Validator

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]

SCHEMA = Path(__file__).with_name("review-report.v3.schema.json")
GOLDENS = Path(__file__).parent.parent / "golden" / "report"


def valid(report: dict[str, Json]) -> bool:
    """Whether the report meets the schema, which must itself be a valid one."""
    schema = cast("dict[str, Json]", json.loads(SCHEMA.read_text()))
    Draft202012Validator.check_schema(schema)
    # jsonschema's deprecated overload leaves the method partly untyped.
    return Draft202012Validator(schema).is_valid(report)  # pyright: ignore[reportUnknownMemberType]


def golden(name: str) -> dict[str, Json]:
    """The kernel's golden report of this name."""
    return cast("dict[str, Json]", json.loads((GOLDENS / name).read_text()))


def plan() -> dict[str, Json]:
    """A complete post plan alone, as the poster's tests read it."""
    return golden("review-report.v3.json")


def report() -> dict[str, Json]:
    """A finished run's report, as `state report review --json` prints it."""
    return golden("review-report.v3.run.json")


@pytest.mark.parametrize(
    "name",
    [
        "review-report.v3.json",
        "review-report.v3.in-progress.json",
        "review-report.v3.run.json",
    ],
)
def test_the_golden_validates(name: str) -> None:
    assert valid(golden(name))


def test_a_report_of_a_sha_256_commit_validates() -> None:
    report = plan()
    report["headSha"] = "0123456789abcdef" * 4

    assert valid(report)


def test_a_report_of_a_short_sha_is_invalid() -> None:
    report = plan()
    report["headSha"] = "0123456"

    assert not valid(report)


def with_inline_path(path: str) -> dict[str, Json]:
    """The complete plan, its first inline comment on this path."""
    report = plan()
    part = cast("list[dict[str, Json]]", report["parts"])[0]
    cast("list[dict[str, Json]]", part["inline"])[0]["path"] = path
    return report


def test_a_path_the_kernel_takes_validates() -> None:
    assert valid(with_inline_path("src/Ünï-cöde_1.hs"))


# Each breaks the kernel's parsePath once: a space, a Zs space, a line break
# Haskell's isSpace misses, each of its three refused characters, and nothing.
@pytest.mark.parametrize(
    "path", ["a b.hs", "a\u00a0b.hs", "a\u2028b.hs", "a:b.hs", "a`b.hs", "a<b.hs", ""]
)
def test_a_path_the_kernel_refuses_is_invalid(path: str) -> None:
    assert not valid(with_inline_path(path))


def test_a_report_without_its_parts_is_invalid() -> None:
    report = plan()
    del report["parts"]

    assert not valid(report)


# The run fields


@pytest.mark.parametrize(
    "field", ["pr", "verdict", "shortfalls", "uncovered", "findings"]
)
def test_a_report_with_its_run_but_without_a_run_field_is_invalid(field: str) -> None:
    run_report = report()
    del run_report[field]

    assert not valid(run_report)


def test_a_run_of_an_unknown_status_is_invalid() -> None:
    run_report = report()
    run_report["run"] = {"id": "00010203", "status": "paused"}

    assert not valid(run_report)


def test_uncovered_files_by_rule_id_validate() -> None:
    run_report = report()
    run_report["uncovered"] = {"blockers": ["src/Api.hs", "src/Db.hs"]}

    assert valid(run_report)


def test_an_uncovered_file_listed_twice_is_invalid() -> None:
    run_report = report()
    run_report["uncovered"] = {"blockers": ["src/Api.hs", "src/Api.hs"]}

    assert not valid(run_report)


def incomplete(shortfalls: list[Json]) -> dict[str, Json]:
    """The finished run's report, its verdict incomplete, with these shortfalls."""
    run_report = report()
    run_report["verdict"] = "incomplete"
    run_report["shortfalls"] = shortfalls
    return run_report


def in_progress(verdict: str, shortfalls: list[Json]) -> dict[str, Json]:
    """The run's report at its triaged stage, with this verdict and these shortfalls."""
    run_report = report()
    run_report["progress"] = {"kind": "in_progress", "stage": "triaged"}
    run_report["run"] = {"id": "00010203", "status": "active"}
    run_report["verdict"] = verdict
    run_report["shortfalls"] = shortfalls
    return run_report


def test_an_incomplete_report_with_its_shortfalls_validates() -> None:
    assert valid(
        incomplete(
            [
                {"kind": "no_plan"},
                {"kind": "slot_failed", "reviewer": "blockers", "shard": "api"},
                {"kind": "slot_unsettled", "reviewer": "G1", "shard": None},
                {"kind": "no_diff"},
                {"kind": "low_coverage"},
                {"kind": "unsettled", "findings": ["1.blockers.1", "1.bugs.2"]},
            ]
        )
    )


def test_an_unfinished_report_with_its_not_terminal_shortfall_validates() -> None:
    assert valid(
        in_progress("incomplete", [{"kind": "no_plan"}, {"kind": "not_terminal"}])
    )


def test_an_incomplete_report_without_a_shortfall_is_invalid() -> None:
    assert not valid(incomplete([]))


def test_a_judged_report_with_a_shortfall_is_invalid() -> None:
    run_report = report()
    run_report["shortfalls"] = [{"kind": "no_plan"}]

    assert not valid(run_report)


@pytest.mark.parametrize("verdict", ["mergeable", "changes_needed", "dont_merge"])
def test_an_unfinished_report_with_a_verdict_is_invalid(verdict: str) -> None:
    assert not valid(in_progress(verdict, []))


def test_an_unfinished_report_without_its_not_terminal_shortfall_is_invalid() -> None:
    assert not valid(in_progress("incomplete", [{"kind": "no_plan"}]))


def test_an_unfinished_report_with_two_not_terminal_shortfalls_is_invalid() -> None:
    assert not valid(
        in_progress("incomplete", [{"kind": "not_terminal"}, {"kind": "not_terminal"}])
    )


def test_a_finished_report_with_a_not_terminal_shortfall_is_invalid() -> None:
    assert not valid(incomplete([{"kind": "not_terminal"}]))


# The run's status and the review's progress, as Report.hs pairs them.


def of_status(run_report: dict[str, Json], status: str) -> dict[str, Json]:
    """This report, its run in this status."""
    run_report["run"] = {"id": "00010203", "status": status}
    return run_report


@pytest.mark.parametrize("status", ["active", "stopped"])
def test_an_unfinished_runs_report_in_progress_validates(status: str) -> None:
    unfinished = in_progress("incomplete", [{"kind": "not_terminal"}])

    assert valid(of_status(unfinished, status))


def test_a_finished_runs_report_in_progress_is_invalid() -> None:
    unfinished = in_progress("incomplete", [{"kind": "not_terminal"}])

    assert not valid(of_status(unfinished, "finished"))


@pytest.mark.parametrize("status", ["active", "stopped"])
def test_an_unfinished_runs_complete_report_is_invalid(status: str) -> None:
    assert not valid(of_status(report(), status))


@pytest.mark.parametrize(
    "shortfall",
    [
        {"kind": "no_reason"},
        {"kind": "slot_failed"},
        {"kind": "slot_unsettled", "reviewer": ""},
        {"kind": "slot_failed", "reviewer": "blockers", "shard": ""},
        {"kind": "unsettled"},
        {"kind": "unsettled", "findings": []},
        {"kind": "unsettled", "findings": ["blockers.1"]},
    ],
)
def test_a_shortfall_short_of_its_data_is_invalid(shortfall: Json) -> None:
    assert not valid(incomplete([shortfall]))


# The findings

ENUMS = GOLDENS / "sarif-enums.json"


def finding_properties() -> dict[str, Json]:
    """The finding properties' schema, where the closed lists sit."""
    schema = cast("dict[str, Json]", json.loads(SCHEMA.read_text()))
    defs = cast("dict[str, Json]", schema["$defs"])
    finding = cast("dict[str, Json]", defs["finding"])
    properties = cast("dict[str, Json]", finding["properties"])
    return cast(
        "dict[str, Json]",
        cast("dict[str, Json]", properties["properties"])["properties"],
    )


def test_the_closed_lists_are_the_kernels_wire_names() -> None:
    enums = cast("dict[str, Json]", json.loads(ENUMS.read_text()))
    properties = finding_properties()

    assert {
        key: cast("dict[str, Json]", properties[key])["enum"] for key in enums
    } == enums


def findings(run_report: dict[str, Json]) -> list[dict[str, Json]]:
    return cast("list[dict[str, Json]]", run_report["findings"])


def kept(run_report: dict[str, Json]) -> dict[str, Json]:
    """The report's first kept finding's properties."""
    finding = next(f for f in findings(run_report) if not f["suppressions"])
    return cast("dict[str, Json]", finding["properties"])


def dropped(run_report: dict[str, Json]) -> dict[str, Json]:
    """The report's first dropped finding's properties."""
    finding = next(f for f in findings(run_report) if f["suppressions"])
    return cast("dict[str, Json]", finding["properties"])


def test_a_kept_finding_without_its_category_is_invalid() -> None:
    run_report = report()
    del kept(run_report)["category"]

    assert not valid(run_report)


def test_a_dropped_finding_without_its_discard_reason_is_invalid() -> None:
    run_report = report()
    del dropped(run_report)["discardReason"]

    assert not valid(run_report)


def test_a_dropped_finding_with_a_placement_is_invalid() -> None:
    run_report = report()
    dropped(run_report)["placement"] = "summary"

    assert not valid(run_report)


def test_a_dropped_finding_with_a_why_is_invalid() -> None:
    run_report = report()
    dropped(run_report)["why"] = "The count is lost."

    assert not valid(run_report)


def test_a_kept_finding_without_its_why_validates() -> None:
    run_report = report()
    del kept(run_report)["why"]

    assert valid(run_report)


@pytest.mark.parametrize(
    "data",
    [
        {"category": "performance"},
        {"confidence": "confirmed"},
        {"requirement": "R1"},
        {"rulePath": "docs/rules.md"},
    ],
)
def test_a_dropped_finding_with_a_categorys_data_is_invalid(
    data: dict[str, Json],
) -> None:
    run_report = report()
    dropped(run_report).update(data)

    assert not valid(run_report)


@pytest.mark.parametrize(
    "data",
    [
        {"discardReason": "fixed"},
        {"duplicateOf": "1.bugs.1"},
        {"evidence": {"artifactLocation": {"uri": "a.py"}, "region": {"startLine": 1}}},
    ],
)
def test_a_kept_finding_with_a_discards_data_is_invalid(data: dict[str, Json]) -> None:
    run_report = report()
    kept(run_report).update(data)

    assert not valid(run_report)


def test_a_kept_finding_without_its_placement_is_invalid() -> None:
    run_report = report()
    del kept(run_report)["placement"]

    assert not valid(run_report)


def test_a_disproved_finding_validates() -> None:
    run_report = report()
    kept(run_report)["placement"] = "disproved"

    assert valid(run_report)


def test_an_unproven_finding_validates() -> None:
    run_report = report()
    kept(run_report)["placement"] = "unproven"

    assert valid(run_report)


def test_an_unsettled_finding_validates() -> None:
    run_report = report()
    kept(run_report)["placement"] = "unsettled"

    assert valid(run_report)


PR_REVIEW_KEPT: dict[str, Json] = {
    "exposure": "unstated",
    "verification": "proven",
    "reportedSeverity": "blocker",
    "cappedBy": "exposure",
}


def test_a_pr_reviews_capped_finding_validates() -> None:
    run_report = report()
    kept(run_report).update(PR_REVIEW_KEPT)
    dropped(run_report)["exposure"] = "stored"

    assert valid(run_report)


@pytest.mark.parametrize(
    ("dropped_key", "implied_by"),
    [
        ("reportedSeverity", "cappedBy"),
        ("verification", "reportedSeverity"),
        ("exposure", "verification"),
    ],
)
def test_a_pr_review_finding_short_of_what_a_property_implies_is_invalid(
    dropped_key: str, implied_by: str
) -> None:
    run_report = report()
    properties = kept(run_report)
    properties.update(PR_REVIEW_KEPT)
    del properties[dropped_key]

    assert not valid(run_report), f"{implied_by} without {dropped_key}"


@pytest.mark.parametrize(
    "verification", ["unproven", "disproven", "pending", "not_checked"]
)
def test_an_unproven_finding_with_a_reported_severity_is_invalid(
    verification: str,
) -> None:
    run_report = report()
    kept(run_report).update(PR_REVIEW_KEPT | {"verification": verification})

    assert not valid(run_report)


def test_a_proven_finding_without_its_reported_severity_is_invalid() -> None:
    run_report = report()
    properties = kept(run_report)
    properties.update(PR_REVIEW_KEPT)
    del properties["reportedSeverity"]
    del properties["cappedBy"]

    assert not valid(run_report)


@pytest.mark.parametrize("key", ["verification", "reportedSeverity", "cappedBy"])
def test_a_dropped_finding_with_a_verification_fact_is_invalid(key: str) -> None:
    run_report = report()
    dropped(run_report).update({"exposure": "stored", key: PR_REVIEW_KEPT[key]})

    assert not valid(run_report)


CATEGORY_DATA: dict[str, dict[str, Json]] = {
    "bug": {"confidence": "confirmed"},
    "security": {"confidence": "potential"},
    "data_integrity": {"confidence": "confirmed"},
    "requirement": {"requirement": "R1"},
    "rule": {"rulePath": ".claude/rules/haskell.md"},
}


@pytest.mark.parametrize("category", CATEGORY_DATA)
def test_a_kept_finding_with_its_categorys_data_validates(category: str) -> None:
    run_report = report()
    kept(run_report).update({"category": category, **CATEGORY_DATA[category]})

    assert valid(run_report)


@pytest.mark.parametrize("category", CATEGORY_DATA)
def test_a_kept_finding_without_its_categorys_data_is_invalid(category: str) -> None:
    run_report = report()
    kept(run_report)["category"] = category

    assert not valid(run_report)


def test_a_duplicate_with_its_kept_finding_validates() -> None:
    run_report = report()
    dropped(run_report).update(
        {"discardReason": "duplicate", "duplicateOf": "1.tests.1"}
    )

    assert valid(run_report)


def test_a_duplicate_without_its_kept_finding_is_invalid() -> None:
    run_report = report()
    dropped(run_report)["discardReason"] = "duplicate"

    assert not valid(run_report)


def test_a_malformed_finding_id_is_invalid() -> None:
    run_report = report()
    kept(run_report)["findingId"] = "blockers.1"

    assert not valid(run_report)


def test_a_malformed_duplicate_of_is_invalid() -> None:
    run_report = report()
    dropped(run_report)["duplicateOf"] = "blockers.1"

    assert not valid(run_report)


def test_a_blank_reviewer_is_invalid() -> None:
    run_report = report()
    kept(run_report)["reviewer"] = ""

    assert not valid(run_report)


def test_a_file_level_finding_validates() -> None:
    run_report = report()
    kept(run_report)["placement"] = "file_level"

    assert valid(run_report)


def test_an_unposted_placement_is_invalid() -> None:
    run_report = report()
    kept(run_report)["placement"] = "unposted"

    assert not valid(run_report)


def test_a_security_finding_with_its_cwe_as_a_taxon_validates() -> None:
    run_report = report()
    finding = next(f for f in findings(run_report) if not f["suppressions"])
    cast("dict[str, Json]", finding["properties"]).update(
        {"category": "security", "confidence": "potential"}
    )
    finding["taxa"] = [{"id": "79", "toolComponent": {"name": "CWE"}}]

    assert valid(run_report)
