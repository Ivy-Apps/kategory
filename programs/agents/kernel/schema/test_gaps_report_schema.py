"""The gaps report's JSON Schema: it is a valid draft 2020-12 schema, the
kernel's golden report validates against it, a row that breaks it does
not, and its enums are the kernel's names."""

import json
from pathlib import Path
from typing import cast

from jsonschema import Draft202012Validator

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]

SCHEMA = Path(__file__).with_name("gaps-report.v1.schema.json")
GOLDEN = (
    Path(__file__).parent.parent / "test" / "golden" / "report" / "gaps-report.json"
)
ENUMS = GOLDEN.with_name("gap-enums.json")


def valid(report: dict[str, Json]) -> bool:
    """Whether the report meets the schema, which must itself be a valid one."""
    schema = cast("dict[str, Json]", json.loads(SCHEMA.read_text()))
    Draft202012Validator.check_schema(schema)
    # jsonschema's deprecated overload leaves the method partly untyped.
    return Draft202012Validator(schema).is_valid(report)  # pyright: ignore[reportUnknownMemberType]


def golden() -> dict[str, Json]:
    return cast("dict[str, Json]", json.loads(GOLDEN.read_text()))


def with_first_gap(changes: dict[str, Json]) -> dict[str, Json]:
    """The golden report, its first gap's fields changed."""
    report = golden()
    gaps = cast("list[dict[str, Json]]", report["gaps"])
    gaps[0].update(changes)
    return report


def test_the_golden_report_validates() -> None:
    assert valid(golden())


def test_a_report_of_no_gap_validates() -> None:
    assert valid({"version": 1, "gaps": []})


def test_a_new_optional_field_validates() -> None:
    assert valid(with_first_gap({"area": "plan"}))


def test_a_linked_status_is_invalid() -> None:
    assert not valid(with_first_gap({"status": "linked"}))


def test_a_root_that_is_no_event_ref_is_invalid() -> None:
    assert not valid(with_first_gap({"root": "a1:0"}))
    assert not valid(with_first_gap({"root": "a1"}))


def test_a_gap_without_its_repo_is_invalid() -> None:
    report = golden()
    del cast("list[dict[str, Json]]", report["gaps"])[0]["repo"]

    assert not valid(report)


def test_the_enums_are_the_kernels() -> None:
    """The kernel's own names, which Data.Report.GapsSpec pins in the golden."""
    schema = cast("dict[str, dict[str, Json]]", json.loads(SCHEMA.read_text()))
    gap = cast("dict[str, Json]", schema["$defs"]["gap"])
    fields = cast("dict[str, dict[str, Json]]", gap["properties"])
    enums = cast("dict[str, Json]", json.loads(ENUMS.read_text()))

    assert {field: fields[field]["enum"] for field in enums} == enums


def test_another_version_is_invalid() -> None:
    report = golden()
    report["version"] = 2

    assert not valid(report)
