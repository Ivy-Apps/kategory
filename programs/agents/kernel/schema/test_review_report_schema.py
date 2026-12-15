"""The review report's JSON Schemas: each is a valid draft 2020-12 schema, the
kernel's golden reports validate against them, and a finished run's v2 report
must carry its review, and an incomplete one the shortfalls that make it."""

import json
from pathlib import Path
from typing import cast

import pytest
from jsonschema import Draft202012Validator

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]

SCHEMA = Path(__file__).with_name("review-report.v2.schema.json")
GOLDEN = (
    Path(__file__).parent.parent / "test" / "golden" / "report" / "review-report.json"
)


SCHEMA_V3 = SCHEMA.with_name("review-report.v3.schema.json")


def valid(report: dict[str, Json], schema_file: Path = SCHEMA) -> bool:
    """Whether the report meets the schema, which must itself be a valid one."""
    schema = cast("dict[str, Json]", json.loads(schema_file.read_text()))
    Draft202012Validator.check_schema(schema)
    # jsonschema's deprecated overload leaves the method partly untyped.
    return Draft202012Validator(schema).is_valid(report)  # pyright: ignore[reportUnknownMemberType]


def valid_v3(report: dict[str, Json]) -> bool:
    return valid(report, SCHEMA_V3)


def golden() -> dict[str, Json]:
    return cast("dict[str, Json]", json.loads(GOLDEN.read_text()))


def golden_v3(name: str) -> dict[str, Json]:
    """The kernel's v3 golden of this name, beside the v2 one."""
    return cast("dict[str, Json]", json.loads(GOLDEN.with_name(name).read_text()))


def test_the_complete_v3_golden_validates() -> None:
    assert valid_v3(golden_v3("review-report.v3.json"))


def test_the_in_progress_v3_golden_validates() -> None:
    assert valid_v3(golden_v3("review-report.v3.in-progress.json"))


def test_a_v3_report_of_a_sha_256_commit_validates() -> None:
    report = golden_v3("review-report.v3.json")
    report["headSha"] = "0123456789abcdef" * 4

    assert valid_v3(report)


def test_a_v3_report_of_a_short_sha_is_invalid() -> None:
    report = golden_v3("review-report.v3.json")
    report["headSha"] = "0123456"

    assert not valid_v3(report)


def with_inline_path(path: str) -> dict[str, Json]:
    """The complete v3 golden, its first inline comment on this path."""
    report = golden_v3("review-report.v3.json")
    part = cast("list[dict[str, Json]]", report["parts"])[0]
    cast("list[dict[str, Json]]", part["inline"])[0]["path"] = path
    return report


def test_a_v3_path_the_kernel_takes_validates() -> None:
    assert valid_v3(with_inline_path("src/Ünï-cöde_1.hs"))


# Each breaks the kernel's parsePath once: a space, a Zs space, a line break
# Haskell's isSpace misses, each of its three refused characters, and nothing.
@pytest.mark.parametrize(
    "path", ["a b.hs", "a\u00a0b.hs", "a\u2028b.hs", "a:b.hs", "a`b.hs", "a<b.hs", ""]
)
def test_a_v3_path_the_kernel_refuses_is_invalid(path: str) -> None:
    assert not valid_v3(with_inline_path(path))


def test_a_v3_report_without_its_parts_is_invalid() -> None:
    report = golden_v3("review-report.v3.json")
    del report["parts"]

    assert not valid_v3(report)


def test_the_golden_report_validates() -> None:
    assert valid(golden())


def test_an_unfinished_report_needs_no_review() -> None:
    report: dict[str, Json] = {
        "version": 2,
        "run": {"id": "00010203", "status": "active"},
        "pr": "https://github.com/o/r/pull/1",
        "headSha": None,
        "round": 2,
    }

    assert valid(report)


def test_a_finished_report_an_older_kernel_wrote_without_uncovered_validates() -> None:
    report = golden()
    del report["uncovered"]

    assert valid(report)


def test_uncovered_files_by_rule_id_validate() -> None:
    report = golden()
    report["uncovered"] = {"blockers": ["src/Api.hs", "src/Db.hs"]}

    assert valid(report)


def test_an_uncovered_file_listed_twice_is_invalid() -> None:
    report = golden()
    report["uncovered"] = {"blockers": ["src/Api.hs", "src/Api.hs"]}

    assert not valid(report)


def test_a_finished_report_without_its_findings_is_invalid() -> None:
    report = golden()
    del report["findings"]

    assert not valid(report)


def test_a_finished_report_without_its_fallback_summary_is_invalid() -> None:
    report = golden()
    rendered = cast("dict[str, Json]", report["rendered"])
    del rendered["fallback"]

    assert not valid(report)


def incomplete(shortfalls: list[Json]) -> dict[str, Json]:
    """The golden report, its verdict incomplete, with these shortfalls."""
    report = golden()
    report["verdict"] = "incomplete"
    report["shortfalls"] = shortfalls
    return report


def test_an_incomplete_report_with_its_shortfalls_validates() -> None:
    assert valid(
        incomplete(
            [
                {"kind": "no_plan"},
                {"kind": "slot_failed", "reviewer": "blockers"},
                {"kind": "slot_unsettled", "reviewer": "G1"},
                {"kind": "no_diff"},
                {"kind": "low_coverage"},
            ]
        )
    )


def test_an_incomplete_report_without_a_shortfall_is_invalid() -> None:
    report = incomplete([])
    assert not valid(report)
    del report["shortfalls"]
    assert not valid(report)


def test_a_judged_report_with_a_shortfall_is_invalid() -> None:
    report = golden()
    report["shortfalls"] = [{"kind": "no_plan"}]

    assert not valid(report)


def test_a_shortfall_of_an_unknown_kind_is_invalid() -> None:
    assert not valid(incomplete([{"kind": "no_reason"}]))


def test_a_slot_shortfall_without_its_reviewer_is_invalid() -> None:
    assert not valid(incomplete([{"kind": "slot_failed"}]))


def test_a_finished_report_without_its_coverage_is_invalid() -> None:
    report = golden()
    del report["coverage"]

    assert not valid(report)


ENUMS = GOLDEN.with_name("sarif-enums.json")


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


def test_a_kept_finding_without_its_category_is_invalid() -> None:
    report = golden()
    kept = next(
        f
        for f in cast("list[dict[str, Json]]", report["findings"])
        if not f["suppressions"]
    )
    del cast("dict[str, Json]", kept["properties"])["category"]

    assert not valid(report)


def test_a_dropped_finding_without_its_discard_reason_is_invalid() -> None:
    report = golden()
    dropped = next(
        f
        for f in cast("list[dict[str, Json]]", report["findings"])
        if f["suppressions"]
    )
    del cast("dict[str, Json]", dropped["properties"])["discardReason"]

    assert not valid(report)


def test_a_security_finding_with_its_cwe_as_a_taxon_validates() -> None:
    report = golden()
    kept = next(
        f
        for f in cast("list[dict[str, Json]]", report["findings"])
        if not f["suppressions"]
    )
    cast("dict[str, Json]", kept["properties"]).update(
        {"category": "security", "confidence": "potential"}
    )
    kept["taxa"] = [{"id": "79", "toolComponent": {"name": "CWE"}}]

    assert valid(report)
