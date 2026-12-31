"""
Tests for dd-sheet-linter.py — the DD XLSX read-only validator.

The validator is cert-adjacent tooling, so its checks must hold 100%. Run with the DD-lint venv
(openpyxl + pytest), see the "DD reference tooling" section of CLAUDE.md:

    references/dd/tools/.venv-dd-lint/bin/python -m pytest references/dd/tools/test_dd_sheet_linter.py

The venv is intentionally kept out of git.
"""

from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import tempfile
from pathlib import Path

from openpyxl import Workbook

# Load the hyphenated script by path.
_LINTER_PATH = Path(__file__).parent / "dd-sheet-linter.py"
_spec = importlib.util.spec_from_file_location("dd_sheet_linter", _LINTER_PATH)
assert _spec and _spec.loader
linter = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(linter)


def _fields(*rows) -> list[dict]:
    """Build the list-of-dicts shape sheet_to_dicts produces — empty (None) cells omitted, so a
    missing key reads as absent."""
    cols = ["ResourceName", "StandardName", "SimpleDataType", "LookupStatus"]
    return [{c: v for c, v in zip(cols, r) if v is not None} for r in rows]


# --- sheet_to_dicts ------------------------------------------------------------------------------


def test_sheet_to_dicts_omits_empty_cells():
    wb = Workbook()
    ws = wb.active
    ws.append(["A", "B", "C"])
    ws.append([1, None, 3])
    ws.append([None, None, None])
    rows = linter.sheet_to_dicts(ws)
    assert rows[0] == {"A": 1, "C": 3}  # B omitted (empty)
    assert rows[1] == {}  # all-empty row


# --- type_status_warnings (SimpleDataType / LookupStatus agreement) ------------------------------


def test_agreement_passes_consistent_rows():
    rows = _fields(
        ("Property", "StandardStatus", "String List, Single", "Locked with Enumerations"),
        ("Property", "Appliances", "String List, Multi", "Open with Enumerations"),
        ("Property", "ListPrice", "Number", None),
        ("Property", "PublicRemarks", "String", None),
        ("Media", "MediaModificationTimestamp", "Timestamp", None),
    )
    assert linter.type_status_warnings(rows) == []


def test_agreement_flags_lookupstatus_on_non_enum():
    # Direction (a): the two real DD 2.1 cases.
    rows = _fields(
        ("HistoryTransactional", "ClassName", "String", "Open with Enumerations"),
        ("Property", "BuiltPre1978YN", "Boolean", "Open"),
    )
    warnings = linter.type_status_warnings(rows)
    assert len(warnings) == 2
    assert any(w.startswith("HistoryTransactional.ClassName:") and "not an enumeration" in w for w in warnings)
    assert any(w.startswith("Property.BuiltPre1978YN:") and "not an enumeration" in w for w in warnings)


def test_agreement_flags_enum_type_without_status():
    # Direction (b): an enumeration data type carrying no LookupStatus.
    rows = _fields(
        ("Property", "OrphanEnum", "String List, Single", None),
        ("Property", "OrphanMulti", "String List, Multi", ""),  # empty string counts as absent
    )
    warnings = linter.type_status_warnings(rows)
    assert len(warnings) == 2
    assert all("carries no LookupStatus" in w for w in warnings)


def test_agreement_qualifies_label_by_resource():
    # ClassName appears on many resources; only one row disagrees — the label must pinpoint it.
    rows = _fields(
        ("ContactListings", "ClassName", "String List, Single", "Open with Enumerations"),
        ("HistoryTransactional", "ClassName", "String", "Open with Enumerations"),
    )
    warnings = linter.type_status_warnings(rows)
    assert len(warnings) == 1
    assert warnings[0].startswith("HistoryTransactional.ClassName:")


def test_agreement_skips_rows_without_field_name():
    rows = _fields(("Property", None, "String", "Open"))  # StandardName missing -> skipped
    assert linter.type_status_warnings(rows) == []


# --- empty_enumeration_errors (a non-Open LookupStatus must define values) -----------------------


def _enum_fields(*rows) -> list[dict]:
    """(ResourceName, StandardName, LookupName, LookupStatus) -> sheet_to_dicts shape."""
    cols = ["ResourceName", "StandardName", "LookupName", "LookupStatus"]
    return [{c: v for c, v in zip(cols, r) if v is not None} for r in rows]


def _lookups(*rows) -> list[dict]:
    """(LookupName, StandardLookupValue) -> sheet_to_dicts shape."""
    cols = ["LookupName", "StandardLookupValue"]
    return [{c: v for c, v in zip(cols, r) if v is not None} for r in rows]


def test_empty_enumeration_flags_non_open_without_values():
    fields = _enum_fields(
        ("Property", "MlsStatus", "MlsStatus", "Locked with Enumerations"),        # has values -> ok
        ("Property", "ExtraFeatures", "ExtraFeatures", "Open with Enumerations"),   # no values -> error
    )
    lookups = _lookups(("MlsStatus", "Active"), ("MlsStatus", "Closed"))
    errs = linter.empty_enumeration_errors(fields, lookups)
    assert len(errs) == 1
    assert "ExtraFeatures" in errs[0] and "Open with Enumerations" in errs[0]


def test_empty_enumeration_ignores_open_lookups():
    # Open lookups are provider-defined and legitimately carry no RESO values.
    fields = _enum_fields(("Property", "City", "City", "Open"))
    assert linter.empty_enumeration_errors(fields, []) == []


def test_empty_enumeration_passes_when_values_present():
    fields = _enum_fields(("Field", "Type", "FieldDataTypes", "Open with Enumerations"))
    lookups = _lookups(("FieldDataTypes", "Edm.String"), ("FieldDataTypes", "Edm.Int64"))
    assert linter.empty_enumeration_errors(fields, lookups) == []


def test_empty_enumeration_dedupes_shared_lookup():
    # A shared LookupName bound by several non-Open fields is reported once, not per field.
    fields = _enum_fields(
        ("Property", "A", "SharedEnum", "Open with Enumerations"),
        ("Member", "B", "SharedEnum", "Locked with Enumerations"),
    )
    errs = linter.empty_enumeration_errors(fields, [])  # SharedEnum defines no values
    assert len(errs) == 1
    assert "SharedEnum" in errs[0]


def test_empty_enumeration_skips_open_and_unbound_fields():
    fields = _enum_fields(
        ("Property", "ListPrice", None, None),        # no lookup binding -> skipped
        ("Property", "SomeEnum", "SomeEnum", None),   # no LookupStatus -> skipped (caught by §11 instead)
    )
    assert linter.empty_enumeration_errors(fields, []) == []


# --- synonym_collisions (per-resource, matching Commander enforcement) ---------------------------


def _syn_fields(*rows) -> list[dict]:
    """(ResourceName, StandardName, Synonyms) -> sheet_to_dicts shape."""
    cols = ["ResourceName", "StandardName", "Synonyms"]
    return [{c: v for c, v in zip(cols, r) if v is not None} for r in rows]


def test_synonym_collision_flags_same_resource():
    # A synonym that is also a StandardName on the SAME resource is a real contradiction.
    fields = _syn_fields(
        ("Property", "StructureType", "OtherName"),
        ("Property", "OtherName", None),  # OtherName is a StandardName on Property
    )
    errs = linter.synonym_collisions(fields)
    assert len(errs) == 1
    assert "OtherName" in errs[0] and "Property" in errs[0]


def test_synonym_collision_ignores_cross_resource():
    # The real DD shape: Member.SourceSystemMemberKey lists SourceSystemAgentKey as a synonym, and
    # SourceSystemAgentKey is a legitimate standard field on Showing -> NOT a conflict.
    fields = _syn_fields(
        ("Member", "SourceSystemMemberKey", "SourceSystemAgentKey"),
        ("Showing", "SourceSystemAgentKey", None),
    )
    assert linter.synonym_collisions(fields) == []


def test_synonym_collision_ignores_self_reference():
    fields = _syn_fields(("Property", "Foo", "Foo"))  # a field listing its own name is not a collision
    assert linter.synonym_collisions(fields) == []


def test_synonym_collision_handles_missing_synonyms():
    fields = _syn_fields(("Property", "Foo", None), ("Property", "Bar", ""))
    assert linter.synonym_collisions(fields) == []


# --- end-to-end (full validator over a fixture workbook) -----------------------------------------


def test_end_to_end_flags_and_exits_nonzero():
    wb = Workbook()
    fields = wb.active
    fields.title = "Fields"
    fields.append(["ResourceName", "StandardName", "SimpleDataType", "LookupStatus"])
    fields.append(["Property", "ListPrice", "Number", None])                  # clean
    fields.append(["Property", "badName", "String", None])                    # not PascalCase -> error
    fields.append(["HistoryTransactional", "ClassName", "String", "Open with Enumerations"])  # agreement warn
    lookups = wb.create_sheet("Lookups")
    lookups.append(["LookupName", "StandardLookupValue"])
    lookups.append(["Sewer", "Public Sewer"])

    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "fixture.xlsx")
        wb.save(path)
        result = subprocess.run(
            [sys.executable, str(_LINTER_PATH), path], capture_output=True, text=True
        )

    assert result.returncode == 1  # the PascalCase error fails the run
    assert "pascal-case" in result.stdout
    assert "badName" in result.stdout
    assert "type-status-agreement" in result.stdout
    assert "HistoryTransactional.ClassName" in result.stdout


def test_end_to_end_flags_empty_enumeration():
    wb = Workbook()
    fields = wb.active
    fields.title = "Fields"
    fields.append(["ResourceName", "StandardName", "SimpleDataType", "LookupName", "LookupStatus"])
    fields.append(["Property", "GoodEnum", "String List, Single", "GoodEnum", "Open with Enumerations"])   # has value -> ok
    fields.append(["Property", "BadEnum", "String List, Single", "BadEnum", "Locked with Enumerations"])   # no value -> error
    fields.append(["Property", "OpenEnum", "String List, Single", "OpenEnum", "Open"])                     # open -> ok
    lookups = wb.create_sheet("Lookups")
    lookups.append(["LookupName", "StandardLookupValue"])
    lookups.append(["GoodEnum", "Yes"])

    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "fixture.xlsx")
        wb.save(path)
        result = subprocess.run(
            [sys.executable, str(_LINTER_PATH), path], capture_output=True, text=True
        )

    assert result.returncode == 1  # the empty enumeration is an error
    assert "empty-enumeration" in result.stdout
    assert "BadEnum" in result.stdout
    assert result.stdout.count("defines no values") == 1  # only BadEnum; GoodEnum + OpenEnum are clean
    assert "referential" not in result.stdout  # the removed name-match note must not resurface


# --- the version 2 layout (Model, Field and Lookup tabs) -----------------------------------------
#
# Names here are either from published versions (1.7, 2.0, 2.1) or made up for the test.


def _ws(header, *rows, title="Field"):
    wb = Workbook()
    ws = wb.active
    ws.title = title
    ws.append(header)
    for r in rows:
        ws.append(list(r))
    return ws


def test_edge_whitespace_flags_any_text_cell_once_per_value():
    ws = _ws(
        ["LookupName", "StandardLookupValue", "Definition"],
        ("PoolFeatures ", "Heated", "A heated pool."),
        ("PoolFeatures ", "Indoor", "An indoor pool."),
        ("Sewer", " Septic", "A septic system. "),
        ("Sewer", "Public Sewer", "Connected to a public sewer."),
        title="Lookup",
    )
    out = linter.edge_whitespace_cells(ws, "Lookup")
    assert len(out) == 3
    assert any("'PoolFeatures '" in m and "rows 2-3" in m for m in out)
    assert any("' Septic'" in m and "row 4" in m for m in out)
    assert any("Definition" in m and "row 4" in m for m in out)


def test_edge_whitespace_ignores_inner_spaces_and_non_text():
    ws = _ws(["StandardLookupValue", "SuggestedLength"], ("Public Sewer", 25), title="Lookup")
    assert linter.edge_whitespace_cells(ws, "Lookup") == []


def test_simple_identifier_flags_invalid_names():
    rows = [
        {"ModelName": "Property", "ModelType": "Resource"},
        {"ModelName": "Lot Size", "ModelType": "Shape"},
        {"ModelName": "1stFloor", "ModelType": "Shape"},
        {"ModelName": "Open-House", "ModelType": "Resource"},
        {"ModelName": "A" * 129, "ModelType": "Resource"},
    ]
    out = linter.simple_identifier_errors(rows, ["ModelName"], "Model")
    assert len(out) == 4
    assert not any("'Property'" in m for m in out)


def test_simple_identifier_accepts_the_odata_production():
    rows = [{"StandardName": n} for n in ("ListPrice", "_Private", "Doh1", "A" * 128)]
    assert linter.simple_identifier_errors(rows, ["StandardName"], "Field") == []


def test_simple_identifier_skips_blank_cells_and_missing_columns():
    assert linter.simple_identifier_errors([{"StandardName": "ListPrice"}], ["SourceModelName"], "Field") == []


def test_lookup_name_mismatch_names_the_spelling_that_exists():
    fields = [
        {"ModelName": "Property", "StandardName": "RoadSurface", "LookupName": "Roadsurface",
         "LookupStatus": "Open with Enumerations"},
        {"ModelName": "Property", "StandardName": "Sewer", "LookupName": "Sewer",
         "LookupStatus": "Open with Enumerations"},
    ]
    lookups = [
        {"LookupName": "RoadSurface", "StandardLookupValue": "Gravel"},
        {"LookupName": "Sewer", "StandardLookupValue": "Public Sewer"},
    ]
    out = linter.lookup_name_mismatches(fields, lookups, resource_col="ModelName")
    assert len(out) == 1
    assert "Property.RoadSurface" in out[0] and "'Roadsurface'" in out[0] and "'RoadSurface'" in out[0]


def test_lookup_name_mismatch_ignores_open_fields_with_no_values():
    fields = [{"ModelName": "Property", "StandardName": "City", "LookupName": "City", "LookupStatus": "Open"}]
    assert linter.lookup_name_mismatches(fields, [], resource_col="ModelName") == []


def _occurrences(field_rows=(), lookup_rows=(), model_rows=(), release="2.2"):
    tabs = {
        "Field": [dict(zip(("ModelName", "StandardName", "LookupName", "AddedInVersion"), r)) for r in field_rows],
        "Lookup": [dict(zip(("LookupName", "StandardLookupValue", "AddedInVersion"), r)) for r in lookup_rows],
        "Model": [dict(zip(("ModelName", "AddedInVersion"), r)) for r in model_rows],
    }
    return linter.identifier_occurrences(tabs, release)


def test_case_only_collision_with_a_new_name_is_an_error():
    occ = _occurrences(
        field_rows=[("Property", "RoadSurface", "Roadsurface", "2.2")],
        lookup_rows=[("RoadSurface", "Gravel", "2.2")],
    )
    errors, warnings = linter.case_only_collisions(occ)
    assert len(errors) == 1 and not warnings
    assert "Roadsurface" in errors[0] and "RoadSurface" in errors[0]


def test_case_only_collision_between_published_names_is_a_warning():
    occ = _occurrences(field_rows=[
        ("Property", "OriginatingSystemID", None, "1.5"),
        ("Association", "OriginatingSystemId", None, "2.0"),
    ])
    errors, warnings = linter.case_only_collisions(occ)
    assert not errors and len(warnings) == 1
    assert "OriginatingSystemID" in warnings[0] and "OriginatingSystemId" in warnings[0]


def test_no_collision_when_names_match_exactly():
    occ = _occurrences(
        field_rows=[("Property", "Sewer", "Sewer", "1.7"), ("Building", "Sewer", "Sewer", "2.1")],
        lookup_rows=[("Sewer", "Public Sewer", "1.7")],
    )
    assert linter.case_only_collisions(occ) == ([], [])


def test_new_name_with_an_all_capitals_acronym_is_an_error():
    occ = _occurrences(field_rows=[("Example", "ExampleURL", None, "2.2"), ("Example", "ExampleMLSId", None, "2.3")])
    errors, warnings = linter.acronym_findings(occ)
    assert len(errors) == 2 and not warnings
    assert any("ExampleURL" in m and "ExampleUrl" in m for m in errors)
    assert any("ExampleMLSId" in m and "ExampleMlsId" in m for m in errors)


def test_new_element_reusing_a_published_name_is_a_warning():
    occ = _occurrences(field_rows=[("Property", "ListAgentAOR", "AOR", "1.7"), ("Example", "ListAgentAOR", "AOR", "2.3")])
    errors, warnings = linter.acronym_findings(occ)
    assert not errors
    assert len(warnings) == 1 and "ListAgentAOR" in warnings[0] and "Example.ListAgentAOR" in warnings[0]


def test_published_names_and_the_yn_suffix_pass_the_acronym_check():
    occ = _occurrences(field_rows=[
        ("Property", "MediaURL", None, "1.7"),
        ("Property", "ExampleYN", None, "2.2"),
        ("Property", "ListAgentMlsId", None, "2.2"),
    ])
    assert linter.acronym_findings(occ) == ([], [])


def test_acronym_check_is_skipped_without_a_release():
    occ = _occurrences(field_rows=[("Example", "ExampleURL", None, "2.2")], release=None)
    assert linter.acronym_findings(occ) == ([], [])


def test_rows_added_in_a_future_version_must_be_draft():
    rows = [
        {"ModelName": "Property", "StandardName": "ListPrice", "ElementStatus": "Active", "AddedInVersion": "1.7"},
        {"ModelName": "Property", "StandardName": "NewThing", "ElementStatus": "Draft", "AddedInVersion": "2.3"},
        {"ModelName": "Property", "StandardName": "Early", "ElementStatus": "Active", "AddedInVersion": "2.3"},
        {"ModelName": "Property", "StandardName": "Voted", "ElementStatus": "Approved", "AddedInVersion": 2.3},
    ]
    out = linter.status_version_errors(rows, "2.2", lambda r: f"{r['ModelName']}.{r['StandardName']}", "Field")
    assert len(out) == 2
    assert any("Active" in m and "Property.Early" in m for m in out)
    assert any("Approved" in m and "Property.Voted" in m for m in out)


def test_rows_with_no_element_status_are_errors():
    rows = [{"LookupName": "ExampleZones", "StandardLookupValue": "Zone A", "AddedInVersion": "2.0"}]
    out = linter.status_version_errors(rows, "2.2", lambda r: f"{r['LookupName']}:{r['StandardLookupValue']}", "Lookup")
    assert len(out) == 1 and "no ElementStatus" in out[0] and "ExampleZones:Zone A" in out[0]


def test_status_version_check_is_skipped_without_a_release():
    rows = [{"StandardName": "Early", "ElementStatus": "Active", "AddedInVersion": "2.3"}]
    assert linter.status_version_errors(rows, None, lambda r: r["StandardName"], "Field") == []


def _v2_workbook(path, field_rows, lookup_rows, model_rows):
    wb = Workbook()
    model = wb.active
    model.title = "Model"
    model.append(["ModelName", "ModelType", "AddedInVersion"])
    for r in model_rows:
        model.append(list(r))
    field = wb.create_sheet("Field")
    field.append(["ModelName", "StandardName", "SimpleDataType", "LookupStatus", "LookupName", "ElementStatus", "AddedInVersion"])
    for r in field_rows:
        field.append(list(r))
    lookup = wb.create_sheet("Lookup")
    lookup.append(["LookupName", "StandardLookupValue", "ElementStatus", "AddedInVersion"])
    for r in lookup_rows:
        lookup.append(list(r))
    wb.save(path)


def test_end_to_end_reads_the_version_2_layout():
    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "v2.xlsx")
        _v2_workbook(
            path,
            field_rows=[
                ("Property", "Sewer", "String List, Multi", "Open with Enumerations", "Sewer", "Active", "1.7"),
                ("Property", "RoadSurface", "String List, Single", "Open with Enumerations", "Roadsurface", "Draft", "2.2"),
                ("Property", "ExampleURL", "String", None, None, "Active", "2.3"),
            ],
            lookup_rows=[("Sewer", "Public Sewer", "Active", "1.7"), ("RoadSurface ", "Gravel", "Draft", "2.2")],
            model_rows=[("Property", "Resource", "1.7"), ("Lot Size", "Shape", "2.2")],
        )
        result = subprocess.run(
            [sys.executable, str(_LINTER_PATH), path, "--release", "2.2"], capture_output=True, text=True
        )

    assert result.returncode == 1
    assert "Missing required sheet" not in result.stdout
    for check in ("edge-whitespace", "simple-identifier", "lookup-name", "case-only", "new-name-acronym", "status-version"):
        assert f"[{check}]" in result.stdout, check
    assert "'Lot Size'" in result.stdout
    assert "Property.ExampleURL" in result.stdout


def test_end_to_end_clean_version_2_sheet_passes():
    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "v2.xlsx")
        _v2_workbook(
            path,
            field_rows=[("Property", "Sewer", "String List, Multi", "Open with Enumerations", "Sewer", "Active", "1.7")],
            lookup_rows=[("Sewer", "Public Sewer", "Active", "1.7")],
            model_rows=[("Property", "Resource", "1.7"), ("LotDimensions", "Shape", "2.2")],
        )
        result = subprocess.run(
            [sys.executable, str(_LINTER_PATH), path, "--release", "2.2"], capture_output=True, text=True
        )

    assert result.returncode == 0, result.stdout
    assert "Errors" not in result.stdout
