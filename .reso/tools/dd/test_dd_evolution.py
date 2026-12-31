"""
Tests for dd_model.py and dd_evolution.py: reading either sheet layout into one shape, and
classifying every change between two Data Dictionary versions under the RESO versioning rules
(versioning.md at the repository root).

These tests were written before the code they test. Each section names the rule it holds:

  Layout              the same element reads the same from either layout and from either JSON
                      shape, so moving to the Model, Field and Lookup layout is not itself a change
                      to the standard
  Break test          a change is breaking when an element's standard location or type changes
  Coexistence         what a provider may do while an element changes, by the field's multiplicity
  Minor version       a minor version ships no breaking change and nothing undecided
  Supported changes   every change row comes from a difference between the two versions
  Considerations      the version-consideration block in Notes and Guidance
  Seeding             a system has the element its tested version requires, before and after
  Change Log          every change has a Change Log row, and every row a change
  Reading             versions, cells and duplicate rows as real sheets write them, and the v2
                      columns the legacy layout does not have
  Comparing           the cases the sections above leave open: respellings, references,
                      statuses, links and the v2 columns
  Known answers       on the generated JSON, with the sheets as the control: DD 1.7 to 2.0 is
                      major; DD 2.0 to 2.1 is minor with no breaking change

Names that are not in a published Data Dictionary are made up for the test.

Run with the DD tooling venv (openpyxl + pytest):

    .reso/tools/dd/.venv-dd-lint/bin/python -m pytest .reso/tools/dd/test_dd_evolution.py
"""

from __future__ import annotations

import json
import re
import sys
import zipfile
from dataclasses import replace
from pathlib import Path

import pytest
from openpyxl import Workbook

sys.path.insert(0, str(Path(__file__).parent))

import dd_evolution as ev  # noqa: E402
from dd_model import (  # noqa: E402
    LEGACY, V2, DdVersion, Field, LookupValue, Model, detect_layout, read_json, read_sheet, version_key)

REPO = Path(__file__).resolve().parents[3]
SHEETS = REPO / "references" / "dd"
JSONS = SHEETS / "json"


# --- builders --------------------------------------------------------------------------------------


def dd(version: str, fields=(), lookups=(), models=None) -> DdVersion:
    """A version from fields and lookups; the models default to the ones the fields name."""
    if models is None:
        models = tuple(Model(name) for name in sorted({f.model for f in fields}))
    return DdVersion(version, tuple(models), tuple(fields), tuple(lookups))


def text_field(model: str, name: str, **kw) -> Field:
    return Field(model=model, name=name, simple_type=kw.pop("simple_type", "String"), **kw)


def enum_field(model: str, name: str, lookup: str, multi: bool = False, **kw) -> Field:
    return Field(
        model=model,
        name=name,
        simple_type="String List, Multi" if multi else "String List, Single",
        lookup_name=lookup,
        lookup_status=kw.pop("lookup_status", "Open with Enumerations"),
        collection=multi,
        **kw,
    )


def value(lookup: str, standard: str, **kw) -> LookupValue:
    return LookupValue(lookup_name=lookup, value=standard, **kw)


def only(changes, kind):
    found = [c for c in changes if c.kind == kind]
    assert len(found) == 1, f"expected one {kind} change, got {[(c.kind, c.element) for c in changes]}"
    return found[0]


def write_workbook(path: Path, tabs: dict) -> Path:
    """Write {tab name: [header, row, row, ...]} to an XLSX file."""
    wb = Workbook()
    wb.remove(wb.active)
    for title, rows in tabs.items():
        ws = wb.create_sheet(title)
        for row in rows:
            ws.append(list(row))
    wb.save(path)
    return path


# --- Layout ----------------------------------------------------------------------------------------


def test_layout_is_read_from_the_tab_names():
    assert detect_layout(["Fields", "Lookups"]) == LEGACY
    assert detect_layout(["Fields", "Lookups", "Changes", "Version Info"]) == LEGACY
    assert detect_layout(["Model", "Field", "Lookup", "Change Log"]) == V2


def test_an_unknown_layout_is_refused_not_guessed():
    with pytest.raises(ValueError):
        detect_layout(["Sheet1"])


LEGACY_TABS = {
    "Fields": [
        ["ResourceName", "StandardName", "DisplayName", "Definition", "SimpleDataType", "LookupName",
         "LookupStatus", "SugMaxLength", "WikiPageUrl"],
        ["Property", "ListPrice", "List Price", "The current price.", "Number", None, None, 14,
         "https://dd.reso.org/DD2.1/Property/ListPrice/"],
        ["Property", "Appliances", "Appliances", "Appliances included.", "String List, Multi", "Appliances",
         "Open with Enumerations", 1024, "https://dd.reso.org/DD2.1/Property/Appliances/"],
        ["Property", "StandardStatus", "Standard Status", "The status.", "String List, Single", "StandardStatus",
         "Locked with Enumerations", 50, "https://dd.reso.org/DD2.1/Property/StandardStatus/"],
    ],
    "Lookups": [
        ["LookupName", "StandardLookupValue", "LegacyODataValue", "Definition", "WikiPageUrl"],
        ["Appliances", "Dishwasher", "Dishwasher", "A dishwasher.", "https://dd.reso.org/DD2.1/lookups/Appliances/Dishwasher/"],
        ["StandardStatus", "Active", "Active", "Active listing.", "https://dd.reso.org/DD2.1/lookups/StandardStatus/Active/"],
    ],
}

V2_TABS = {
    "Model": [
        ["ModelName", "ModelType", "Definition", "AddedInVersion"],
        ["Property", "Resource", "Listings.", None],
    ],
    "Field": [
        ["ModelName", "StandardName", "DisplayName", "Definition", "SimpleDataType", "LookupName", "LookupStatus",
         "CollectionYN", "SuggestedLength", "SuggestedPrecision", "ElementStatus", "AddedInVersion"],
        ["Property", "ListPrice", "List Price", "The current price.", "Number", None, None, None, None, 14,
         "Active", None],
        ["Property", "Appliances", "Appliances", "Appliances included.", "String List, Multi", "Appliances",
         "Open with Enumerations", True, 1024, None, "Active", None],
        ["Property", "StandardStatus", "Standard Status", "The status.", "String List, Single", "StandardStatus",
         "Locked with Enumerations", None, 50, None, "Active", "2.0"],
        ["Property", "SampleFutureField", "Sample Future Field", "Proposed.", "String", None, None, None, 50, None,
         "Approved", "2.3"],
    ],
    "Lookup": [
        ["LookupName", "StandardLookupValue", "LegacyODataValue", "Definition", "ElementStatus", "AddedInVersion"],
        ["Appliances", "Dishwasher", "Dishwasher", "A dishwasher.", "Active", None],
        ["StandardStatus", "Active", "Active", "Active listing.", "Active", None],
    ],
    "Change Log": [["Change Type", "ModelName", "FieldName"]],
}


def test_the_same_elements_read_from_either_layout_are_not_a_change(tmp_path):
    legacy = read_sheet(str(write_workbook(tmp_path / "legacy.xlsx", LEGACY_TABS)), "2.1")
    v2 = read_sheet(str(write_workbook(tmp_path / "v2.xlsx", V2_TABS)), "2.2")
    assert ev.classify(legacy, v2) == ()


def test_a_v2_sheet_read_as_a_version_holds_only_the_rows_added_by_then(tmp_path):
    v2 = read_sheet(str(write_workbook(tmp_path / "v2.xlsx", V2_TABS)), "2.2")
    names = {f.name for f in v2.fields}
    assert names == {"ListPrice", "Appliances", "StandardStatus"}  # SampleFutureField is 2.3


def test_multiplicity_reads_the_same_from_either_layout(tmp_path):
    legacy = read_sheet(str(write_workbook(tmp_path / "legacy.xlsx", LEGACY_TABS)), "2.1")
    v2 = read_sheet(str(write_workbook(tmp_path / "v2.xlsx", V2_TABS)), "2.2")
    for version in (legacy, v2):
        by_name = {f.name: f for f in version.fields}
        assert by_name["Appliances"].collection is True
        assert by_name["StandardStatus"].collection is False
        assert by_name["ListPrice"].collection is False


def test_lookup_status_reads_from_the_field_in_either_layout(tmp_path):
    for path, version in ((write_workbook(tmp_path / "l.xlsx", LEGACY_TABS), "2.1"),
                          (write_workbook(tmp_path / "v.xlsx", V2_TABS), "2.2")):
        by_name = {f.name: f for f in read_sheet(str(path), version).fields}
        assert by_name["StandardStatus"].lookup_status == "Locked with Enumerations"


def _annotations(standard_name: str, description: str, legacy: str = "") -> list:
    found = [{"term": "RESO.OData.Metadata.StandardName", "value": standard_name},
             {"term": "Core.Description", "value": description}]
    return found + ([{"term": "RESO.OData.Metadata.LegacyODataValue", "value": legacy}] if legacy else [])


# The legacy JSON for LEGACY_TABS, in the shape dd-{ver}.json has today.
LEGACY_JSON = {
    "version": "2.1",
    "resources": [{"resourceName": "Property"}],
    "fields": [
        {"resourceName": "Property", "fieldName": "ListPrice", "type": "Edm.Decimal", "isEnumeration": False,
         "annotations": _annotations("List Price", "The current price.")},
        {"resourceName": "Property", "fieldName": "Appliances", "type": "org.reso.metadata.enums.Appliances",
         "isEnumeration": True, "isCollection": True, "lookupStatus": "Open with Enumerations",
         "annotations": _annotations("Appliances", "Appliances included.")},
        {"resourceName": "Property", "fieldName": "StandardStatus", "type": "org.reso.metadata.enums.StandardStatus",
         "isEnumeration": True, "lookupStatus": "Locked with Enumerations",
         "annotations": _annotations("Standard Status", "The status.")},
    ],
    "lookups": [
        {"lookupName": "org.reso.metadata.enums.Appliances", "lookupValue": "Dishwasher", "type": "Edm.Int32",
         "annotations": _annotations("Dishwasher", "A dishwasher.", "Dishwasher")},
        {"lookupName": "org.reso.metadata.enums.StandardStatus", "lookupValue": "Active", "type": "Edm.Int32",
         "annotations": _annotations("Active", "Active listing.", "Active")},
    ],
}


def _v2_json(tabs: dict) -> dict:
    """The v2 JSON for a v2 sheet: one array per tab, one object per row, one property per column."""
    return {tab: [dict(zip(rows[0], row)) for row in rows[1:]] for tab, rows in tabs.items()}


def write_json(path: Path, content: dict) -> Path:
    path.write_text(json.dumps(content))
    return path


def test_the_same_elements_read_from_either_json_shape_are_not_a_change(tmp_path):
    legacy = read_json(str(write_json(tmp_path / "dd-2.1.json", LEGACY_JSON)), "2.1")
    v2 = read_json(str(write_json(tmp_path / "dd-2.2.json", _v2_json(V2_TABS))), "2.2")
    assert ev.classify(legacy, v2) == ()


def test_a_character_written_as_a_character_reference_reads_as_the_character(tmp_path):
    """DD 1.7 wrote some characters as references, &#xc5;land Islands for Åland Islands; the JSON is
    UTF-8, so they read as the characters they stand for, hexadecimal or decimal."""
    plain = read_json(str(write_json(tmp_path / "plain.json", _v2_json(V2_TABS))), "2.2")
    target = next(v for v in plain.lookups)
    encoded_tabs = {tab: [list(row) for row in rows] for tab, rows in V2_TABS.items()}
    lookup_rows = encoded_tabs["Lookup"]
    column = lookup_rows[0].index("StandardLookupValue")
    row = next(r for r in lookup_rows[1:] if r[column] == target.value)
    row[column] = "".join(f"&#x{ord(ch):x};" if i == 0 else f"&#{ord(ch)};" if i == 1 else ch
                          for i, ch in enumerate(target.value))
    encoded = read_json(str(write_json(tmp_path / "encoded.json", _v2_json(encoded_tabs))), "2.2")
    assert "&#" in row[column]
    assert ev.classify(plain, encoded) == ()


def test_a_no_break_space_reads_as_a_space(tmp_path):
    """DD 1.7 wrote N.&#xa0;Dak. where DD 2.0 writes N. Dak.: the same name."""
    tabs = {tab: [list(row) for row in rows] for tab, rows in V2_TABS.items()}
    plain = read_json(str(write_json(tmp_path / "plain.json", _v2_json(tabs))), "2.2")
    column = tabs["Model"][0].index("Definition")
    tabs["Model"][1][column] = "Sample\xa0definition &#xa0;text"
    first = read_json(str(write_json(tmp_path / "nbsp.json", _v2_json(tabs))), "2.2")
    tabs["Model"][1][column] = "Sample definition  text"
    second = read_json(str(write_json(tmp_path / "space.json", _v2_json(tabs))), "2.2")
    assert first.models[0].definition == second.models[0].definition == "Sample definition  text"
    assert plain.models


@pytest.mark.parametrize("layout", ["legacy", "v2"])
def test_a_version_reads_the_same_from_its_sheet_and_its_json(tmp_path, layout):
    """The control: if the JSON and the sheet disagree, the generator lost or changed something."""
    if layout == "legacy":
        sheet = read_sheet(str(write_workbook(tmp_path / "l.xlsx", LEGACY_TABS)), "2.1")
        generated = read_json(str(write_json(tmp_path / "l.json", LEGACY_JSON)), "2.1")
    else:
        sheet = read_sheet(str(write_workbook(tmp_path / "v.xlsx", V2_TABS)), "2.2")
        generated = read_json(str(write_json(tmp_path / "v.json", _v2_json(V2_TABS))), "2.2")
    assert ev.classify(sheet, generated) == ()


# --- Break test: what is not breaking ----------------------------------------------------------------


def test_an_added_field_is_minor_and_not_breaking():
    old = dd("2.1", [text_field("Property", "ListPrice")])
    new = dd("2.2", [text_field("Property", "ListPrice"), text_field("Property", "ClosePrice")])
    change = only(ev.classify(old, new), ev.ADD)
    assert (change.element, change.level, change.breaking) == ("Property.ClosePrice", ev.MINOR, False)
    assert change.coexistence == ev.NONE_NEEDED


def test_an_added_lookup_value_is_minor_and_not_breaking():
    old = dd("2.1", [enum_field("Property", "Appliances", "Appliances", multi=True)], [value("Appliances", "Oven")])
    new = dd("2.2", [enum_field("Property", "Appliances", "Appliances", multi=True)],
             [value("Appliances", "Oven"), value("Appliances", "Dishwasher")])
    change = only(ev.classify(old, new), ev.ADD)
    assert (change.element, change.level, change.breaking) == ("Appliances:Dishwasher", ev.MINOR, False)


def test_an_added_model_is_minor_and_not_breaking():
    old = dd("2.1", [text_field("Property", "ListPrice")])
    new = dd("2.2", [text_field("Property", "ListPrice"), text_field("Building", "BuildingName")])
    adds = [c for c in ev.classify(old, new) if c.kind == ev.ADD]
    assert {c.element for c in adds} == {"Building", "Building.BuildingName"}
    assert all(c.level == ev.MINOR and not c.breaking for c in adds)


def test_a_removed_field_is_a_soft_deprecation_the_provider_may_keep_locally():
    old = dd("2.1", [text_field("Property", "ListPrice"), text_field("Property", "OldField")])
    new = dd("2.2", [text_field("Property", "ListPrice")])
    change = only(ev.classify(old, new), ev.SOFT_DEPRECATE)
    assert (change.element, change.level, change.breaking) == ("Property.OldField", ev.MINOR, False)
    assert change.coexistence == ev.LOCAL_FIELD


def test_a_field_marked_deprecated_is_a_soft_deprecation():
    old = dd("2.1", [text_field("Media", "SampleDescription", status="Active")])
    new = dd("2.2", [text_field("Media", "SampleDescription", status="Deprecated")])
    change = only(ev.classify(old, new), ev.SOFT_DEPRECATE)
    assert (change.level, change.breaking) == (ev.MINOR, False)


def test_a_value_removed_from_an_open_lookup_is_a_soft_deprecation():
    field = enum_field("Property", "Appliances", "Appliances", multi=True)
    old = dd("2.1", [field], [value("Appliances", "Oven"), value("Appliances", "Icebox")])
    new = dd("2.2", [field], [value("Appliances", "Oven")])
    change = only(ev.classify(old, new), ev.SOFT_DEPRECATE)
    assert (change.element, change.level, change.breaking) == ("Appliances:Icebox", ev.MINOR, False)


def test_a_definition_change_is_a_patch_that_a_person_reviews_for_meaning():
    old = dd("2.1", [text_field("Property", "ListPrice", definition="The price.")])
    new = dd("2.2", [text_field("Property", "ListPrice", definition="The current asking price.")])
    change = only(ev.classify(old, new), ev.DEFINITION_CHANGE)
    assert (change.level, change.spec_level, change.breaking, change.needs_review) == (ev.PATCH, ev.PATCH, False, True)


def test_a_display_name_change_is_a_patch():
    old = dd("2.1", [text_field("Property", "ListPrice", display_name="List Price")])
    new = dd("2.2", [text_field("Property", "ListPrice", display_name="Listing Price")])
    change = only(ev.classify(old, new), ev.DISPLAY_CHANGE)
    assert (change.level, change.breaking) == (ev.PATCH, False)


def test_unchanged_versions_have_no_changes():
    fields = [text_field("Property", "ListPrice"), enum_field("Property", "Appliances", "Appliances", multi=True)]
    values = [value("Appliances", "Oven")]
    assert ev.classify(dd("2.1", fields, values), dd("2.2", fields, values)) == ()


def test_metadata_that_does_not_change_the_standard_is_not_a_change():
    old = dd("2.1", [text_field("Property", "ListPrice", added_in="")])
    new = dd("2.2", [text_field("Property", "ListPrice", added_in="1.7")])
    assert ev.classify(old, new) == ()


# --- Break test: what is breaking ----------------------------------------------------------------


def test_a_type_change_is_major_and_breaking():
    old = dd("2.1", [text_field("Property", "FrontageLength", simple_type="String")])
    new = dd("2.2", [text_field("Property", "FrontageLength", simple_type="Number")])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.old, change.new) == ("SimpleDataType", "String", "Number")
    assert (change.level, change.spec_level, change.breaking) == (ev.MAJOR, ev.MAJOR, True)
    assert change.coexistence == ev.CANNOT_COEXIST


def test_single_to_multi_is_a_type_change():
    old = dd("2.1", [enum_field("Property", "Levels", "Levels", multi=False)])
    new = dd("2.2", [enum_field("Property", "Levels", "Levels", multi=True)])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.level, change.breaking, change.coexistence) == (ev.MAJOR, True, ev.CANNOT_COEXIST)


def test_a_collection_flag_change_alone_is_a_type_change():
    old = dd("2.2", [text_field("Property", "Rooms", simple_type="Shape", source_model="Room", collection=False)])
    new = dd("2.3", [text_field("Property", "Rooms", simple_type="Shape", source_model="Room", collection=True)])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.breaking) == ("CollectionYN", True)


def test_an_expansion_pointing_at_another_model_is_a_type_change():
    old = dd("2.1", [text_field("Property", "ListAgent", simple_type="Resource", source_model="Member")])
    new = dd("2.2", [text_field("Property", "ListAgent", simple_type="Resource", source_model="Sprocket")])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.old, change.new, change.breaking) == ("SourceModelName", "Member", "Sprocket", True)


def test_a_field_pointed_at_another_lookup_is_breaking_although_the_spec_lists_lookupname_as_a_patch():
    old = dd("1.7", [enum_field("Property", "CurrentUse", "CurrentUse", multi=True)])
    new = dd("2.0", [enum_field("Property", "CurrentUse", "CurrentOrPossibleUse", multi=True)])
    change = only(ev.classify(old, new), ev.LOOKUP_CHANGE)
    assert (change.element, change.old, change.new) == ("Property.CurrentUse", "CurrentUse", "CurrentOrPossibleUse")
    assert (change.level, change.spec_level, change.breaking) == (ev.MAJOR, ev.PATCH, True)


LOOKUP_STATUSES = ("Open", "Open with Enumerations", "Locked with Enumerations")


@pytest.mark.parametrize("before, after", [(a, b) for a in LOOKUP_STATUSES for b in LOOKUP_STATUSES if a != b])
def test_any_lookup_status_change_is_a_type_change(before, after):
    """The set attached to a field is part of its type, in either direction."""
    old = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status=before)])
    new = dd("2.2", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status=after)])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.old, change.new) == ("LookupStatus", before, after)
    assert (change.level, change.breaking) == (ev.MAJOR, True)


def test_removing_a_value_from_a_locked_lookup_is_major():
    field = enum_field("Property", "StandardStatus", "StandardStatus", lookup_status="Locked with Enumerations")
    old = dd("2.1", [field], [value("StandardStatus", "Active"), value("StandardStatus", "Hold")])
    new = dd("2.2", [field], [value("StandardStatus", "Active")])
    change = only(ev.classify(old, new), ev.REMOVE_FROM_CLOSED)
    assert (change.element, change.level, change.breaking) == ("StandardStatus:Hold", ev.MAJOR, True)


def test_recasing_a_field_name_is_one_major_change_not_a_deprecation_and_an_addition():
    old = dd("2.1", [text_field("Property", "PropertySubType")])
    new = dd("2.2", [text_field("Property", "PropertySubtype")])
    changes = ev.classify(old, new)
    change = only(changes, ev.RECASE)
    assert (change.old, change.new, change.level, change.breaking) == ("PropertySubType", "PropertySubtype", ev.MAJOR, True)
    assert not [c for c in changes if c.kind in (ev.ADD, ev.SOFT_DEPRECATE)]


def test_a_recased_name_is_a_replacement_so_both_spellings_may_stand_side_by_side():
    old = dd("2.1", [text_field("Property", "PropertySubType")])
    new = dd("2.2", [text_field("Property", "PropertySubtype")])
    assert only(ev.classify(old, new), ev.RECASE).coexistence == ev.PARALLEL


def test_a_recased_field_cannot_keep_a_spelling_the_dd_lists_as_a_disallowed_synonym():
    old = dd("2.1", [text_field("Property", "PropertySubType")])
    new = dd("2.2", [text_field("Property", "PropertySubtype", synonyms=("PropertySubType",))])
    assert only(ev.classify(old, new), ev.RECASE).coexistence == ev.CANNOT_COEXIST


def test_recasing_a_lookup_value_is_major():
    field = enum_field("Property", "Appliances", "Appliances", multi=True)
    old = dd("2.1", [field], [value("Appliances", "Wine Cooler")])
    new = dd("2.2", [field], [value("Appliances", "Wine cooler")])
    change = only(ev.classify(old, new), ev.RECASE)
    assert (change.element, change.level, change.breaking) == ("Appliances:Wine cooler", ev.MAJOR, True)
    assert change.coexistence == ev.PARALLEL


def test_recasing_a_model_name_is_major():
    old = dd("2.1", [text_field("OUID", "OrganizationName")])
    new = dd("2.2", [text_field("Ouid", "OrganizationName")])
    recases = [c for c in ev.classify(old, new) if c.kind == ev.RECASE]
    assert any(c.attribute == "ModelName" and (c.old, c.new) == ("OUID", "Ouid") for c in recases)
    assert all(c.level == ev.MAJOR and c.breaking for c in recases)


def test_recasing_a_legacy_odata_value_is_major():
    field = enum_field("Property", "Appliances", "Appliances", multi=True)
    old = dd("2.1", [field], [value("Appliances", "Wine Cooler", legacy_odata_value="WineCooler")])
    new = dd("2.2", [field], [value("Appliances", "Wine Cooler", legacy_odata_value="Winecooler")])
    change = only(ev.classify(old, new), ev.RECASE)
    assert (change.attribute, change.level, change.breaking) == ("LegacyODataValue", ev.MAJOR, True)


def test_a_replacement_field_is_major_and_may_stand_beside_the_current_one():
    old = dd("2.1", [text_field("Property", "LotSizeUnits")])
    new = dd("2.2", [text_field("Property", "LotSizeUnits", status="Deprecated", replaced_by="Property.LotSizeUnit"),
                     text_field("Property", "LotSizeUnit")])
    change = only(ev.classify(old, new), ev.REPLACE)
    assert (change.old, change.new, change.level, change.breaking) == (
        "Property.LotSizeUnits", "Property.LotSizeUnit", ev.MAJOR, True)
    assert change.coexistence == ev.PARALLEL


def test_a_field_replaced_in_another_model_is_a_move():
    old = dd("2.1", [text_field("Property", "BuilderName")])
    new = dd("2.2", [text_field("Property", "BuilderName", status="Deprecated", replaced_by="Building.BuilderName"),
                     text_field("Building", "BuilderName")])
    change = only(ev.classify(old, new), ev.MOVE)
    assert (change.old, change.new, change.level, change.breaking) == (
        "Property.BuilderName", "Building.BuilderName", ev.MAJOR, True)


def test_a_value_replaced_in_another_lookup_is_a_value_move():
    field_a = enum_field("Property", "ShowingRequirements", "ShowingRequirements", multi=True)
    field_b = enum_field("Property", "ShowingConsiderations", "ShowingConsiderations", multi=True)
    old = dd("1.7", [field_a, field_b], [value("ShowingRequirements", "Day Sleeper")])
    new = dd("2.0", [field_a, field_b], [
        value("ShowingRequirements", "Day Sleeper", status="Deprecated", replaced_by="ShowingConsiderations:Day Sleeper"),
        value("ShowingConsiderations", "Day Sleeper")])
    change = only(ev.classify(old, new), ev.VALUE_MOVE)
    assert (change.level, change.breaking) == (ev.MAJOR, True)


def test_a_name_that_leaves_one_model_and_appears_in_another_without_a_link_is_a_flagged_candidate():
    """From DD 1.7 to 2.0: Field.DisplayName was dropped and SocialMedia.DisplayName exists. They are
    unrelated elements that share a name, which is why a candidate goes to a person."""
    old = dd("1.7", [text_field("Field", "DisplayName")])
    new = dd("2.0", [text_field("SocialMedia", "DisplayName")])
    change = only(ev.classify(old, new), ev.MOVE_CANDIDATE)
    assert (change.old, change.new) == ("Field.DisplayName", "SocialMedia.DisplayName")
    assert (change.needs_review, change.level) == (True, ev.FLAGGED)


def test_a_provider_value_in_an_opened_multi_value_lookup_goes_alongside_the_standard_values():
    old = dd("2.1", [enum_field("Property", "Appliances", "Appliances", multi=True, lookup_status="Locked with Enumerations")])
    new = dd("2.2", [enum_field("Property", "Appliances", "Appliances", multi=True)])
    assert only(ev.classify(old, new), ev.TYPE_CHANGE).coexistence == ev.PARALLEL


def test_a_provider_value_in_an_opened_single_value_lookup_goes_in_a_local_field():
    """As MlsStatus carries what StandardStatus cannot, mapped to the standard value where it can be."""
    old = dd("2.1", [enum_field("Property", "StandardStatus", "StandardStatus", lookup_status="Locked with Enumerations")])
    new = dd("2.2", [enum_field("Property", "StandardStatus", "StandardStatus")])
    assert only(ev.classify(old, new), ev.TYPE_CHANGE).coexistence == ev.LOCAL_FIELD


def test_adding_a_disallowed_synonym_is_major_and_cannot_coexist():
    """A disallowed synonym is a local name the Data Dictionary forbids, not a standard element. A
    provider that uses it has to change its API, and may not keep the old name alongside the new one."""
    old = dd("2.1", [text_field("Property", "ListPrice", synonyms=("AskingPrice",))])
    new = dd("2.2", [text_field("Property", "ListPrice", synonyms=("AskingPrice", "PriceListed"))])
    change = only(ev.classify(old, new), ev.SYNONYM_ADDED)
    assert (change.element, change.new, change.level, change.breaking) == (
        "Property.ListPrice", "PriceListed", ev.MAJOR, True)
    assert change.coexistence == ev.CANNOT_COEXIST


def test_removing_a_disallowed_synonym_is_major():
    """It changes the testing rules on an existing element: a name that used to fail now passes, so a
    consumer that never had to handle it now does. DD 2.0 removed CurrentPrice from ListPrice."""
    old = dd("1.7", [text_field("Property", "ListPrice", synonyms=("AskingPrice", "CurrentPrice"))])
    new = dd("2.0", [text_field("Property", "ListPrice", synonyms=("AskingPrice",))])
    change = only(ev.classify(old, new), ev.SYNONYM_REMOVED)
    assert (change.element, change.old, change.level, change.breaking) == (
        "Property.ListPrice", "CurrentPrice", ev.MAJOR, True)


def test_standardizing_a_value_is_minor_but_forbidding_a_local_name_is_major():
    """Both can force a provider to change what it sends. Adding a standard value is standardization:
    a new element in the Data Dictionary's own namespace, with a testing rule for that element (values
    that look like it or mean the same thing map to it), and no rule changed on an existing element.
    A disallowed synonym standardizes nothing: it forbids a local name on an existing element."""
    old = dd("2.1", [enum_field("Property", "Appliances", "Appliances", multi=True, synonyms=("Equipment",))],
             [value("Appliances", "Oven")])
    new = dd("2.2", [enum_field("Property", "Appliances", "Appliances", multi=True, synonyms=("Equipment", "Fixtures"))],
             [value("Appliances", "Oven"), value("Appliances", "Wine Refrigerator")])
    changes = ev.classify(old, new)
    added, forbidden = only(changes, ev.ADD), only(changes, ev.SYNONYM_ADDED)
    assert (added.element, added.level, added.breaking) == ("Appliances:Wine Refrigerator", ev.MINOR, False)
    assert (forbidden.element, forbidden.level, forbidden.breaking) == ("Property.Appliances", ev.MAJOR, True)


def test_a_change_no_rule_covers_is_unclassified_never_dropped():
    """Removing a synonym from a standard lookup value has no rule yet. Unlike a field's synonyms, a
    value's synonyms are allowed alternate names, so neither the addition nor the removal rule applies."""
    old = dd("2.1", [enum_field("Property", "Appliances", "Appliances", multi=True)],
             [value("Appliances", "Refrigerator", synonyms=("Fridge", "Icebox"))])
    new = dd("2.2", [enum_field("Property", "Appliances", "Appliances", multi=True)],
             [value("Appliances", "Refrigerator", synonyms=("Fridge",))])
    change = only(ev.classify(old, new), ev.UNCLASSIFIED)
    assert (change.element, change.attribute, change.old, change.needs_review) == (
        "Appliances:Refrigerator", "Synonyms", "Icebox", True)


# --- Coexistence ----------------------------------------------------------------------------------


def _value_replacement(multi_fields: int, single_fields: int):
    fields = [enum_field("Property", f"Multi{i}", "Rooms", multi=True) for i in range(multi_fields)] + [
        enum_field("Property", f"Single{i}", "Rooms", multi=False) for i in range(single_fields)]
    old = dd("2.1", fields, [value("Rooms", "Master Bedroom")])
    new = dd("2.2", fields, [value("Rooms", "Master Bedroom", status="Deprecated", replaced_by="Rooms:Primary Bedroom"),
                             value("Rooms", "Primary Bedroom")])
    return only(ev.classify(old, new), ev.REPLACE)


def test_a_value_replaced_in_a_multi_value_lookup_may_be_sent_alongside_the_old_one():
    assert _value_replacement(multi_fields=1, single_fields=0).coexistence == ev.PARALLEL


def test_a_value_replaced_in_a_single_value_lookup_goes_to_a_local_field():
    """A single-value field holds one value, so the replaced one goes in a separate local field."""
    assert _value_replacement(multi_fields=0, single_fields=1).coexistence == ev.LOCAL_FIELD


def test_a_lookup_shared_by_single_and_multi_value_fields_takes_the_stricter_rule():
    assert _value_replacement(multi_fields=1, single_fields=1).coexistence == ev.LOCAL_FIELD



# --- Release level and the minor version ----------------------------------------------------------


def _change(kind, level, breaking=False, needs_review=False):
    return ev.Change(kind, "Property.X", "StandardName", "a", "b", breaking, level, level, ev.NONE_NEEDED, needs_review)


def test_the_release_level_is_the_most_severe_change():
    assert ev.release_level(()) == ev.PATCH
    assert ev.release_level((_change(ev.DEFINITION_CHANGE, ev.PATCH),)) == ev.PATCH
    assert ev.release_level((_change(ev.DEFINITION_CHANGE, ev.PATCH), _change(ev.ADD, ev.MINOR))) == ev.MINOR
    assert ev.release_level((_change(ev.ADD, ev.MINOR), _change(ev.TYPE_CHANGE, ev.MAJOR, True))) == ev.MAJOR


def test_a_minor_version_may_add_and_soft_deprecate():
    changes = (_change(ev.ADD, ev.MINOR), _change(ev.SOFT_DEPRECATE, ev.MINOR), _change(ev.DEFINITION_CHANGE, ev.PATCH))
    assert ev.minor_violations(changes) == ()


def test_a_minor_version_may_not_ship_a_breaking_change():
    breaking = _change(ev.TYPE_CHANGE, ev.MAJOR, breaking=True)
    allowed = _change(ev.ADD, ev.MINOR)
    assert ev.minor_violations((breaking, allowed)) == (breaking,)


def test_an_undecided_change_is_flagged_not_major():
    """Whether an unclassified change or a move candidate breaks anything is not known, so it waits
    for a person instead of raising the level or holding a minor version back."""
    candidate = _change(ev.MOVE_CANDIDATE, ev.FLAGGED, needs_review=True)
    undecided = _change(ev.UNCLASSIFIED, ev.FLAGGED, needs_review=True)
    allowed = _change(ev.ADD, ev.MINOR)
    changes = (candidate, undecided, allowed)
    assert ev.release_level(changes) == ev.MINOR
    assert ev.minor_violations(changes) == ()
    assert ev.flagged(changes) == (candidate, undecided)
    assert ev.release_level((candidate,)) == ev.PATCH


def test_classify_flags_what_no_rule_decides():
    old = dd("2.1", [text_field("Field", "DisplayName"), text_field("Property", "ListPrice", nullable=True)])
    new = dd("2.2", [text_field("SocialMedia", "DisplayName"), text_field("Property", "ListPrice", nullable=False)])
    changes = ev.classify(old, new)
    assert {c.kind for c in ev.flagged(changes)} == {ev.MOVE_CANDIDATE, ev.UNCLASSIFIED}
    assert ev.minor_violations(changes) == ()


# --- Supported changes (a provider's mapping correction is not a change to the standard) ---------------


def test_every_row_the_classifier_produces_is_supported_by_the_versions():
    old = dd("2.1", [text_field("Property", "FrontageLength", simple_type="String")])
    new = dd("2.2", [text_field("Property", "FrontageLength", simple_type="Number"), text_field("Property", "ClosePrice")])
    assert ev.unsupported_changes(ev.classify(old, new), old, new) == ()


def test_a_mapping_correction_with_no_difference_in_the_standard_is_not_a_change():
    fields = [enum_field("Property", "Possession", "Possession", multi=True)]
    values = [value("Possession", "Close Of Escrow")]
    old, new = dd("2.1", fields, values), dd("2.2", fields, values)
    correction = ev.Change(ev.VALUE_MOVE, "Possession:Close Of Escrow", "StandardLookupValue", "COE", "Close Of Escrow",
                           True, ev.MAJOR, ev.MAJOR, ev.CANNOT_COEXIST)
    assert ev.unsupported_changes((correction,), old, new) == (correction,)


# --- Considerations block in Notes and Guidance ------------------------------------------------------

GOOD_BLOCK = (
    "The lookup uses the legacy term Master; the definition uses Primary.\n"
    "\n"
    "DD 3.0 Considerations:\n"
    "- Master is slated to become Primary (provisional, not ratified). Keep Master alongside Primary until 3.0.\n"
)


def test_a_well_formed_considerations_block_passes():
    assert ev.considerations_problems(GOOD_BLOCK, "2.1") == ()


def test_notes_with_no_considerations_block_pass():
    assert ev.considerations_problems("The current price of the listing.", "2.1") == ()


def test_a_bold_heading_is_the_same_heading():
    assert ev.considerations_problems(GOOD_BLOCK.replace("DD 3.0 Considerations:", "**DD 3.0 Considerations:**"), "2.1") == ()


def test_blocks_for_two_later_major_versions_pass():
    notes = GOOD_BLOCK + "\nDD 4.0 Considerations:\n- Draft: the field may move to the Building model.\n"
    assert ev.considerations_problems(notes, "2.1") == ()


@pytest.mark.parametrize("heading", ["Considerations for DD 3.0:", "DD 3.0 considerations:", "DD 3.0 Considerations"])
def test_a_reworded_heading_is_a_problem(heading):
    assert ev.considerations_problems(GOOD_BLOCK.replace("DD 3.0 Considerations:", heading), "2.1")


@pytest.mark.parametrize("target", ["2.0", "2.2", "3.1"])
def test_the_heading_names_a_later_major_version(target):
    assert ev.considerations_problems(GOOD_BLOCK.replace("DD 3.0", f"DD {target}"), "2.1")


def test_an_item_not_marked_provisional_or_draft_is_a_problem():
    assert ev.considerations_problems(GOOD_BLOCK.replace("(provisional, not ratified)", ""), "2.1")


def test_a_heading_with_no_items_is_a_problem():
    assert ev.considerations_problems("General text.\n\nDD 3.0 Considerations:\n", "2.1")


def test_prose_under_the_heading_instead_of_a_list_is_a_problem():
    notes = "DD 3.0 Considerations:\nMaster is slated to become Primary (provisional).\n"
    assert ev.considerations_problems(notes, "2.1")


# --- Seeding: a future element requires the current one ----------------------------------------------


def test_complete_seed_links_pass():
    links = (ev.SeedLink("Rooms:Master Bedroom", "Rooms:Primary Bedroom", "3.0"),)
    assert ev.seeding_problems(links) == ()


def test_a_future_element_without_its_current_prerequisite_is_a_problem():
    assert ev.seeding_problems((ev.SeedLink("", "Rooms:Primary Bedroom", "3.0"),))


def test_a_link_from_an_element_to_itself_is_a_problem():
    assert ev.seeding_problems((ev.SeedLink("Rooms:Primary Bedroom", "Rooms:Primary Bedroom", "3.0"),))


LINK = ev.SeedLink("Rooms:Master Bedroom", "Rooms:Primary Bedroom", "3.0")


@pytest.mark.parametrize("tested, required", [
    ("2.1", "Rooms:Master Bedroom"), ("2.2", "Rooms:Master Bedroom"),
    ("3.0", "Rooms:Primary Bedroom"), ("3.1", "Rooms:Primary Bedroom")])
def test_the_required_element_is_the_one_for_the_version_tested(tested, required):
    assert ev.required_side(LINK, tested) == required


def test_before_the_future_version_the_future_element_requires_the_current_one():
    assert ev.coexistence_problems(LINK, "2.2", frozenset({"Rooms:Primary Bedroom"}))
    assert ev.coexistence_problems(LINK, "2.2", frozenset({"Rooms:Master Bedroom", "Rooms:Primary Bedroom"})) == ()
    assert ev.coexistence_problems(LINK, "2.2", frozenset({"Rooms:Master Bedroom"})) == ()


def test_from_the_future_version_on_the_past_element_requires_the_current_one():
    assert ev.coexistence_problems(LINK, "3.0", frozenset({"Rooms:Master Bedroom"}))
    assert ev.coexistence_problems(LINK, "3.0", frozenset({"Rooms:Master Bedroom", "Rooms:Primary Bedroom"})) == ()
    assert ev.coexistence_problems(LINK, "3.0", frozenset({"Rooms:Primary Bedroom"})) == ()


def test_versions_compare_as_numbers_not_text():
    assert ev.required_side(ev.SeedLink("A:Old", "A:New", "10.0"), "9.0") == "A:Old"


# --- Change Log: every change has a row, and every row a change -------------------------------------


def test_a_change_with_its_change_log_row_passes():
    old = dd("2.1", [text_field("Property", "ListPrice")])
    new = dd("2.2", [text_field("Property", "ListPrice"), text_field("Property", "ClosePrice")])
    rows = (ev.ChangeLogRow("Addition", "Field", model="Property", field="ClosePrice", version="2.2"),)
    assert ev.changelog_problems(ev.classify(old, new), rows, "2.2") == ()


def test_a_change_with_no_change_log_row_is_a_problem():
    """As StreetSuffix's lookup status change in DD 2.1, which no Change Log row records."""
    old = dd("2.0", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status="Open")])
    new = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status="Open with Enumerations")])
    assert ev.changelog_problems(ev.classify(old, new), (), "2.1")


def test_a_change_log_row_with_no_change_behind_it_is_a_problem():
    """As MediaStatus, logged as opened in DD 2.1 while the 2.1 sheet still says Open."""
    same = [enum_field("Media", "MediaStatus", "MediaStatus", lookup_status="Open")]
    rows = (ev.ChangeLogRow("Modification", "Field", model="Media", field="MediaStatus",
                            attribute="Lookup Status", version="2.1"),)
    assert ev.changelog_problems(ev.classify(dd("2.0", same), dd("2.1", same)), rows, "2.1")


def test_a_change_that_reached_an_earlier_version_than_its_row_is_a_problem():
    """As CurrentPrice, logged as dropped from the ListPrice synonyms in DD 2.1 and already gone from
    the 2.0 sheet, probably backported to 2.0. A backport needs its own row."""
    old = dd("1.7", [text_field("Property", "ListPrice", synonyms=("AskingPrice", "CurrentPrice"))])
    new = dd("2.0", [text_field("Property", "ListPrice", synonyms=("AskingPrice",))])
    rows = (ev.ChangeLogRow("Modification", "Field", model="Property", field="ListPrice",
                            attribute="Synonym", version="2.1"),)
    assert ev.changelog_problems(ev.classify(old, new), rows, "2.0")


# --- LookupStatus agrees with its value set (dd-lookup-status-changes.md) --------------------------------


def test_statuses_that_match_their_lists_have_no_problems():
    version = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix"),
                         enum_field("Property", "CountyOrParish", "CountyOrParish", lookup_status="Open")],
                 [value("StreetSuffix", "Avenue")])
    assert ev.lookup_status_problems(version) == ()


def test_an_open_field_with_standard_values_is_a_problem():
    """As Media.MediaStatus in DD 2.1."""
    version = dd("2.1", [enum_field("Media", "MediaStatus", "MediaStatus", lookup_status="Open")],
                 [value("MediaStatus", "Complete")])
    assert [name for name, _ in ev.lookup_status_problems(version)] == ["MediaStatus"]


def test_a_field_with_enumerations_and_no_values_is_a_problem():
    version = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix")])
    assert [name for name, _ in ev.lookup_status_problems(version)] == ["StreetSuffix"]


def test_fields_sharing_a_lookup_with_different_statuses_are_a_problem():
    """Proposed. As SocialMediaType in DD 2.0."""
    version = dd("2.0", [enum_field("OUID", "OrganizationSocialMediaType", "SocialMediaType", lookup_status="Open"),
                         enum_field("Member", "SocialMediaType", "SocialMediaType")],
                 [value("SocialMediaType", "Facebook")])
    assert [name for name, _ in ev.lookup_status_problems(version)] == ["SocialMediaType"]


@pytest.mark.parametrize("version, expected", [("1.7", set()), ("2.0", {"SocialMediaType"}), ("2.1", {"MediaStatus"})])
def test_published_versions_have_exactly_the_known_status_problems(version, expected):
    assert {name for name, _ in ev.lookup_status_problems(_published(version))} == expected


# --- Reading: versions, cells and duplicate rows as real sheets write them -----------------------------


@pytest.mark.parametrize("written, read", [
    ("1.7.0", (1, 7)), ("1.7", (1, 7)), (1.6, (1, 6)), (2.1, (2, 1)), ("2.0", (2,)), (2.0, (2,)), ("", ()),
    (None, ())])
def test_a_version_reads_the_same_however_the_cell_writes_it(written, read):
    """The published sheets write AddedInVersion as 1.7.0, as 1.7 and as the number 1.6."""
    assert version_key(written) == read


@pytest.mark.parametrize("written", ["2.x", "v2.1", "TBD", "2..1"])
def test_text_that_is_not_a_version_is_refused(written):
    with pytest.raises(ValueError):
        version_key(written)


FIELD_HEADER = ["ModelName", "StandardName", "DisplayName", "Definition", "SimpleDataType", "LookupName",
                "LookupStatus", "CollectionYN", "ElementStatus", "AddedInVersion"]


def _v2_workbook(path: Path, field_rows, lookup_rows=(), field_header=FIELD_HEADER) -> Path:
    return write_workbook(path, {
        "Model": [["ModelName", "ModelType"], ["Property", "Resource"]],
        "Field": [field_header, *field_rows],
        "Lookup": [["LookupName", "StandardLookupValue", "LegacyODataValue", "ElementStatus", "AddedInVersion"],
                   *lookup_rows],
        "Change Log": [["Change Type", "ModelName", "FieldName"]],
    })


def test_a_version_number_in_a_cell_reads_as_a_version(tmp_path):
    """A sheet may hold AddedInVersion as a number: 2.3 in a cell is DD 2.3."""
    path = _v2_workbook(tmp_path / "v.xlsx", [
        ["Property", "ListPrice", "List Price", "The price.", "Number", None, None, None, "Active", 1.7],
        ["Property", "SampleFutureField", "Sample Future Field", "Proposed.", "String", None, None, None, "Approved",
         2.3]])
    assert {f.name for f in read_sheet(str(path), "2.2").fields} == {"ListPrice"}
    assert {f.name for f in read_sheet(str(path), "2.3").fields} == {"ListPrice", "SampleFutureField"}


def test_an_added_in_version_that_is_not_a_version_is_refused(tmp_path):
    path = _v2_workbook(tmp_path / "v.xlsx", [
        ["Property", "SampleFutureField", "Sample Future Field", "Proposed.", "String", None, None, None, "Draft",
         "TBD"]])
    with pytest.raises(ValueError, match="AddedInVersion"):
        read_sheet(str(path), "2.2")


def test_a_multi_value_type_holds_several_values_without_collection_yn(tmp_path):
    """A sheet may leave CollectionYN blank on String List, Multi."""
    path = _v2_workbook(tmp_path / "v.xlsx", [
        ["Property", "Appliances", "Appliances", "Appliances included.", "String List, Multi", "Appliances",
         "Open with Enumerations", None, "Active", None]], [["Appliances", "Dishwasher", "Dishwasher", "Active", None]])
    assert read_sheet(str(path), "2.2").fields[0].collection is True


@pytest.mark.parametrize("layout", ["legacy", "v2"])
def test_two_rows_for_one_element_are_refused_not_resolved(tmp_path, layout):
    """Which row is the standard is for a person to decide; the sheet linter reports the pair."""
    if layout == "legacy":
        tabs, version = {**LEGACY_TABS, "Fields": [*LEGACY_TABS["Fields"], LEGACY_TABS["Fields"][1]]}, "2.1"
    else:
        tabs, version = {**V2_TABS, "Field": [*V2_TABS["Field"], V2_TABS["Field"][1]]}, "2.2"
    with pytest.raises(ValueError, match="Property.ListPrice"):
        read_sheet(str(write_workbook(tmp_path / f"{layout}.xlsx", tabs)), version)


def test_every_row_is_read_where_the_file_states_a_smaller_size(tmp_path):
    """A worksheet file states its size, and a read-only reader stops there. An export can state it
    wrong, so the reader reads every row the file holds."""
    path = write_workbook(tmp_path / "v.xlsx", V2_TABS)
    shrunk = tmp_path / "shrunk.xlsx"
    with zipfile.ZipFile(path) as source, zipfile.ZipFile(shrunk, "w") as target:
        for item in source.infolist():
            data = source.read(item.filename)
            if item.filename.startswith("xl/worksheets/"):
                data, count = re.subn(rb'<dimension ref="[^"]*"', b'<dimension ref="A1:A1"', data)
                assert count == 1
            target.writestr(item, data)
    assert {f.name for f in read_sheet(str(shrunk), "2.2").fields} == {"ListPrice", "Appliances", "StandardStatus"}


def test_a_row_with_values_and_half_a_name_is_refused(tmp_path):
    path = _v2_workbook(tmp_path / "v.xlsx", [
        ["Property", None, "List Price", "The price.", "Number", None, None, None, "Active", None]])
    with pytest.raises(ValueError, match="StandardName"):
        read_sheet(str(path), "2.2")


def test_two_different_entries_for_one_element_are_refused_by_the_classifier():
    one = text_field("Property", "ListPrice", definition="The price.")
    other = text_field("Property", "ListPrice", definition="Another price.")
    assert ev.classify(dd("2.1", [one, one]), dd("2.2", [one])) == ()
    with pytest.raises(ValueError, match="Property.ListPrice"):
        ev.classify(dd("2.1", [one, other]), dd("2.2", [one]))


def test_spaces_around_a_name_or_a_definition_are_not_a_change(tmp_path):
    """No Data Dictionary value starts or ends with a space, and the sheet linter reports any that
    does, so a stray space does not make another element."""
    lookups = LEGACY_TABS["Lookups"]
    tabs = {**LEGACY_TABS, "Lookups": [lookups[0], ["Appliances ", " Dishwasher ", "Dishwasher", "A dishwasher. ", None],
                                       lookups[2]]}
    legacy = read_sheet(str(write_workbook(tmp_path / "l.xlsx", tabs)), "2.1")
    v2 = read_sheet(str(write_workbook(tmp_path / "v.xlsx", V2_TABS)), "2.2")
    assert ev.classify(legacy, v2) == ()


@pytest.mark.parametrize("resources", [["Property"], [{"resourceName": "Property"}]])
def test_legacy_json_may_list_its_resources_as_names_or_as_objects(tmp_path, resources):
    content = {**LEGACY_JSON, "resources": resources}
    assert [m.name for m in read_json(str(write_json(tmp_path / "dd.json", content)), "2.1").models] == ["Property"]


def test_legacy_json_whose_models_and_resources_disagree_is_refused(tmp_path):
    content = {**LEGACY_JSON, "models": [{"modelName": "Member", "modelType": "EntityType"}]}
    with pytest.raises(ValueError, match="models and resources"):
        read_json(str(write_json(tmp_path / "dd.json", content)), "2.1")


def test_json_for_another_version_is_refused(tmp_path):
    with pytest.raises(ValueError, match="2.1"):
        read_json(str(write_json(tmp_path / "dd.json", LEGACY_JSON)), "2.0")


def test_json_in_neither_shape_is_refused(tmp_path):
    with pytest.raises(ValueError):
        read_json(str(write_json(tmp_path / "dd.json", {"fields": []})), "2.1")


def test_legacy_json_types_read_back_as_the_sheet_wrote_them(tmp_path):
    """The generator maps each SimpleDataType to an OData type, and the reader maps it back."""
    header = ["ResourceName", "StandardName", "DisplayName", "Definition", "SimpleDataType", "LookupName",
              "LookupStatus", "SourceResource"]
    rows = [
        ["Property", "BedroomsTotal", "Bedrooms Total", "Bedrooms.", "Integer", None, None, None],
        ["Property", "NewConstructionYN", "New Construction", "New.", "Boolean", None, None, None],
        ["Property", "ListingContractDate", "Listing Contract Date", "Signed.", "Date", None, None, None],
        ["Property", "ModificationTimestamp", "Modification Timestamp", "Changed.", "Timestamp", None, None, None],
        ["Property", "ListAgent", "List Agent", "The agent.", "Resource", None, None, "Member"],
        ["Property", "Media", "Media", "The media.", "Collection", None, None, "Media"],
        ["EntityEvent", "EntityEventSequence", "Entity Event Sequence", "The sequence.", "Number", None, None, None],
    ]
    sheet = read_sheet(str(write_workbook(tmp_path / "l.xlsx", {
        "Fields": [header, *rows], "Lookups": [["LookupName", "StandardLookupValue", "LegacyODataValue"]]})), "2.1")

    def field(model, name, odata_type, display, description, **more):
        return {"resourceName": model, "fieldName": name, "type": odata_type, "nullable": True, "isEnumeration": False,
                "annotations": _annotations(display, description), **more}

    generated = {"version": "2.1", "resources": ["EntityEvent", "Property"], "lookups": [], "fields": [
        field("Property", "BedroomsTotal", "Edm.Int64", "Bedrooms Total", "Bedrooms."),
        field("Property", "NewConstructionYN", "Edm.Boolean", "New Construction", "New."),
        field("Property", "ListingContractDate", "Edm.Date", "Listing Contract Date", "Signed."),
        field("Property", "ModificationTimestamp", "Edm.DateTimeOffset", "Modification Timestamp", "Changed."),
        field("Property", "ListAgent", "org.reso.metadata.Member", "List Agent", "The agent.", isExpansion=True,
              typeName="org.reso.metadata.Member", sourceResource="Member"),
        field("Property", "Media", "Collection(org.reso.metadata.Media)", "Media", "The media.", isExpansion=True,
              isCollection=True, typeName="org.reso.metadata.Media", sourceResource="Media"),
        field("EntityEvent", "EntityEventSequence", "Edm.Int64", "Entity Event Sequence", "The sequence."),
    ]}
    assert ev.classify(sheet, read_json(str(write_json(tmp_path / "l.json", generated)), "2.1")) == ()


def test_nullable_reads_from_either_layout(tmp_path):
    """In the v2 layout every field is nullable unless NullableYN is FALSE."""
    path = _v2_workbook(tmp_path / "v.xlsx", [
        ["Property", "ListPrice", "List Price", "The price.", "Number", None, None, None, "Active", None, False],
        ["Property", "ClosePrice", "Close Price", "The price.", "Number", None, None, None, "Active", None, None]],
        field_header=[*FIELD_HEADER, "NullableYN"])
    by_name = {f.name: f for f in read_sheet(str(path), "2.2").fields}
    assert (by_name["ListPrice"].nullable, by_name["ClosePrice"].nullable) == (False, True)
    content = {**LEGACY_JSON, "fields": [{**LEGACY_JSON["fields"][0], "nullable": False}]}
    assert read_json(str(write_json(tmp_path / "dd.json", content)), "2.1").fields[0].nullable is False


def test_the_legacy_layout_states_no_nullability(tmp_path):
    """The legacy sheet has no NullableYN column, and its generated JSON writes nullable true on every
    field because nothing said otherwise. Neither is a statement, so both read as None."""
    sheet = read_sheet(str(write_workbook(tmp_path / "legacy.xlsx", LEGACY_TABS)), "2.1")
    assert {f.nullable for f in sheet.fields} == {None}
    generated = read_json(str(write_json(tmp_path / "dd.json", LEGACY_JSON)), "2.1")
    assert {f.nullable for f in generated.fields} == {None}


def test_nullable_is_compared_once_both_versions_state_it():
    """A first statement of NullableYN is not a change to the field, so a version that states it for
    fields no earlier version stated it for breaks nothing."""
    old = dd("2.1", [text_field("Property", "ListingKey", nullable=None)])
    new = dd("2.2", [text_field("Property", "ListingKey", nullable=False)])
    assert ev.classify(old, new) == ()


def test_a_yes_or_no_cell_that_says_neither_is_refused(tmp_path):
    path = _v2_workbook(tmp_path / "v.xlsx", [
        ["Property", "ListPrice", "List Price", "The price.", "Number", None, None, None, "Active", None, "Maybe"]],
        field_header=[*FIELD_HEADER, "NullableYN"])
    with pytest.raises(ValueError, match="Maybe"):
        read_sheet(str(path), "2.2")


# --- Comparing: respellings, references, statuses, links and the v2 columns ------------------------------


def test_a_change_of_punctuation_in_a_name_is_a_respelling():
    """DD 2.0 respelled the WindowFeatures value Low Emissivity Windows as Low-Emissivity Windows. RESO
    compares names without case, spaces or punctuation, so it is one element with a new spelling."""
    field = enum_field("Property", "WindowFeatures", "WindowFeatures", multi=True)
    old = dd("1.7", [field], [value("WindowFeatures", "Low Emissivity Windows")])
    new = dd("2.0", [field], [value("WindowFeatures", "Low-Emissivity Windows")])
    changes = ev.classify(old, new)
    change = only(changes, ev.RECASE)
    assert (change.element, change.old, change.new, change.level) == (
        "WindowFeatures:Low-Emissivity Windows", "Low Emissivity Windows", "Low-Emissivity Windows", ev.MAJOR)
    assert not [c for c in changes if c.kind in (ev.ADD, ev.SOFT_DEPRECATE)]


def test_a_value_respelled_in_a_lookup_a_single_value_field_uses_goes_to_a_local_field():
    """A single-value field cannot carry two spellings at once, as with a replaced value."""
    field = enum_field("Property", "SampleStatus", "SampleStatus", lookup_status="Locked with Enumerations")
    old = dd("2.1", [field], [value("SampleStatus", "Sample Value")])
    new = dd("2.2", [field], [value("SampleStatus", "Sample value")])
    assert only(ev.classify(old, new), ev.RECASE).coexistence == ev.LOCAL_FIELD


def test_respelling_a_lookup_name_is_one_change_on_the_lookup():
    """Its fields and values follow it, so none of them is reported. versioning.md lists LookupName as
    a PATCH column, but every field that names the lookup sees a new type."""
    old = dd("2.1", [enum_field("Property", "SampleStatus", "SampleLookup")], [value("SampleLookup", "Sample Value")])
    new = dd("2.2", [enum_field("Property", "SampleStatus", "Samplelookup")], [value("Samplelookup", "Sample Value")])
    changes = ev.classify(old, new)
    assert [(c.kind, c.element, c.attribute, c.old, c.new) for c in changes] == [
        (ev.RECASE, "Samplelookup", "LookupName", "SampleLookup", "Samplelookup")]
    assert (changes[0].level, changes[0].spec_level, changes[0].breaking, changes[0].coexistence) == (
        ev.MAJOR, ev.PATCH, True, ev.CANNOT_COEXIST)


def test_a_respelled_model_brings_its_fields_and_the_references_to_it_along():
    old = dd("2.1", [text_field("Gadget", "GadgetKey"),
                     text_field("Property", "SampleGadget", simple_type="Resource", source_model="Gadget")])
    new = dd("2.2", [text_field("GADGET", "GadgetKey"),
                     text_field("Property", "SampleGadget", simple_type="Resource", source_model="GADGET")])
    assert [(c.kind, c.attribute, c.old, c.new) for c in ev.classify(old, new)] == [
        (ev.RECASE, "ModelName", "Gadget", "GADGET")]


def test_a_model_respelled_away_from_a_disallowed_synonym_cannot_coexist():
    old = dd("2.2", [text_field("Gadget", "GadgetKey")])
    new = dd("2.3", [text_field("GADGET", "GadgetKey")], models=[Model("GADGET", synonyms=("Gadget",))])
    assert [c.coexistence for c in ev.classify(old, new) if c.kind == ev.RECASE] == [ev.CANNOT_COEXIST]


def test_a_value_that_leaves_one_lookup_for_another_without_a_link_is_a_candidate():
    """DD 2.0 moved Day Sleeper from ShowingRequirements to ShowingConsiderations."""
    field_a = enum_field("Property", "ShowingRequirements", "ShowingRequirements", multi=True)
    field_b = enum_field("Property", "ShowingConsiderations", "ShowingConsiderations", multi=True)
    old = dd("1.7", [field_a, field_b], [value("ShowingRequirements", "Day Sleeper")])
    new = dd("2.0", [field_a, field_b], [value("ShowingConsiderations", "Day Sleeper")])
    changes = ev.classify(old, new)
    change = only(changes, ev.MOVE_CANDIDATE)
    assert (change.old, change.new, change.level, change.needs_review) == (
        "ShowingRequirements:Day Sleeper", "ShowingConsiderations:Day Sleeper", ev.FLAGGED, True)
    assert not [c for c in changes if c.kind in (ev.ADD, ev.SOFT_DEPRECATE)]


def test_a_replacement_link_to_an_element_the_version_lacks_is_unclassified():
    old = dd("2.1", [text_field("Property", "LotSizeUnits")])
    new = dd("2.2", [text_field("Property", "LotSizeUnits", replaced_by="Property.SampleMissing")])
    change = only(ev.classify(old, new), ev.UNCLASSIFIED)
    assert (change.attribute, change.new, change.needs_review) == ("ReplacedBy", "Property.SampleMissing", True)


def test_a_withdrawn_replacement_link_is_unclassified():
    old = dd("2.1", [text_field("Property", "LotSizeUnits", replaced_by="Property.LotSizeUnit"),
                     text_field("Property", "LotSizeUnit")])
    new = dd("2.2", [text_field("Property", "LotSizeUnits"), text_field("Property", "LotSizeUnit")])
    change = only(ev.classify(old, new), ev.UNCLASSIFIED)
    assert (change.attribute, change.old, change.new) == ("ReplacedBy", "Property.LotSizeUnit", "")


def test_the_element_a_replacement_names_is_not_also_an_addition():
    old = dd("2.1", [text_field("Property", "LotSizeUnits")])
    new = dd("2.2", [text_field("Property", "LotSizeUnits", replaced_by="Property.LotSizeUnit"),
                     text_field("Property", "LotSizeUnit")])
    assert [c.kind for c in ev.classify(old, new)] == [ev.REPLACE]


@pytest.mark.parametrize("before, after", [("Approved", "Active"), ("Proposed", "Active"), ("", "Active"),
                                           ("Draft", "Approved")])
def test_moving_between_statuses_that_keep_an_element_in_the_standard_is_not_a_change(before, after):
    old = dd("2.1", [text_field("Property", "ListPrice", status=before)])
    new = dd("2.2", [text_field("Property", "ListPrice", status=after)])
    assert ev.classify(old, new) == ()


@pytest.mark.parametrize("before, after", [("Deprecated", "Active"), ("Active", "Retired")])
def test_a_status_change_no_rule_covers_is_unclassified(before, after):
    old = dd("2.1", [text_field("Property", "ListPrice", status=before)])
    new = dd("2.2", [text_field("Property", "ListPrice", status=after)])
    change = only(ev.classify(old, new), ev.UNCLASSIFIED)
    assert (change.attribute, change.old, change.new) == ("ElementStatus", before, after)


@pytest.mark.parametrize("before, after, multi, coexistence", [
    ("Open with Enumerations", "Locked with Enumerations", True, ev.LOCAL_FIELD),
    ("Open with Enumerations", "Locked with Enumerations", False, ev.LOCAL_FIELD),
    ("Open", "Locked with Enumerations", False, ev.LOCAL_FIELD),
    ("Open", "Open with Enumerations", True, ev.CANNOT_COEXIST),
    ("Open with Enumerations", "Open", True, ev.PARALLEL),
    ("Open with Enumerations", "Open", False, ev.LOCAL_FIELD),
    ("Locked with Enumerations", "Open", True, ev.PARALLEL)])
def test_what_a_provider_may_do_when_a_lookup_status_changes(before, after, multi, coexistence):
    """From dd-lookup-status-changes.md: closing moves a value with no standard equivalent to a
    separate local field; opening lets a provider's own values go alongside the standard ones in a
    multi-value field and in a separate local field otherwise. Open to Open with Enumerations: a
    provider's own value that means what a new standard value means has to become that value."""
    old = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix", multi=multi, lookup_status=before)])
    new = dd("2.2", [enum_field("Property", "StreetSuffix", "StreetSuffix", multi=multi, lookup_status=after)])
    assert only(ev.classify(old, new), ev.TYPE_CHANGE).coexistence == coexistence


def test_an_unrecognized_lookup_status_is_a_type_change_for_review():
    old = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix")])
    new = dd("2.2", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status="Closed")])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.needs_review, change.coexistence) == ("LookupStatus", True, ev.CANNOT_COEXIST)


def test_a_lookup_status_that_appears_on_a_field_of_the_same_type_is_a_type_change_for_review():
    old = dd("2.1", [text_field("Property", "SampleFlagYN", simple_type="Boolean")])
    new = dd("2.2", [text_field("Property", "SampleFlagYN", simple_type="Boolean", lookup_status="Open")])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.old, change.new, change.needs_review) == ("LookupStatus", "", "Open", True)


def test_a_collection_written_two_ways_is_one_type():
    """The v2 layout may write a multiple expansion as a Resource with CollectionYN set."""
    old = dd("2.1", [text_field("Property", "Media", simple_type="Collection", source_model="Media", collection=True)])
    new = dd("2.2", [text_field("Property", "Media", simple_type="Resource", source_model="Media", collection=True)])
    assert ev.classify(old, new) == ()


def test_a_single_expansion_that_becomes_multiple_is_one_type_change_in_either_layout():
    old = dd("2.1", [text_field("Property", "SampleSource", simple_type="Resource", source_model="OUID")])
    v2 = dd("2.2", [text_field("Property", "SampleSource", simple_type="Resource", source_model="OUID",
                               collection=True)])
    legacy = dd("2.2", [text_field("Property", "SampleSource", simple_type="Collection", source_model="OUID",
                                   collection=True)])
    assert [(c.kind, c.attribute) for c in ev.classify(old, v2)] == [(ev.TYPE_CHANGE, "CollectionYN")]
    assert [(c.kind, c.attribute) for c in ev.classify(old, legacy)] == [(ev.TYPE_CHANGE, "SimpleDataType")]


def test_a_type_change_that_brings_a_lookup_is_one_change():
    """A String has no lookup, so the lookup that comes with String List, Single is part of the type
    change, not a second change."""
    old = dd("2.1", [text_field("Property", "SampleKind")])
    new = dd("2.2", [enum_field("Property", "SampleKind", "SampleKind")])
    assert [(c.kind, c.attribute) for c in ev.classify(old, new)] == [(ev.TYPE_CHANGE, "SimpleDataType")]


def test_a_type_change_that_does_not_say_the_multiplicity_changed_reports_it_too():
    """String List, Multi to String says the field now holds one value; a Shape to a String does not."""
    old = dd("2.2", [text_field("Property", "SampleRooms", simple_type="Shape", source_model="Room", collection=True)])
    new = dd("2.3", [text_field("Property", "SampleRooms", simple_type="String")])
    assert {c.attribute for c in ev.classify(old, new)} == {"SimpleDataType", "CollectionYN"}


def test_a_dropped_source_model_is_a_type_change_for_review():
    old = dd("2.1", [text_field("Property", "ListAgent", simple_type="Resource", source_model="Member")])
    new = dd("2.2", [text_field("Property", "ListAgent", simple_type="Resource")])
    change = only(ev.classify(old, new), ev.TYPE_CHANGE)
    assert (change.attribute, change.old, change.new, change.needs_review) == ("SourceModelName", "Member", "", True)


def test_a_value_removed_from_a_locked_lookup_goes_to_a_local_field():
    field = enum_field("Property", "StandardStatus", "StandardStatus", lookup_status="Locked with Enumerations")
    old = dd("2.1", [field], [value("StandardStatus", "Active"), value("StandardStatus", "Hold")])
    new = dd("2.2", [field], [value("StandardStatus", "Active")])
    assert only(ev.classify(old, new), ev.REMOVE_FROM_CLOSED).coexistence == ev.LOCAL_FIELD


def test_a_nullable_change_is_unclassified():
    """No rule covers NullableYN yet. A field that stops being nullable fails a provider with no value
    to send, and one that becomes nullable can surprise a consumer."""
    old = dd("2.1", [text_field("Property", "ListPrice")])
    new = dd("2.2", [text_field("Property", "ListPrice", nullable=False)])
    change = only(ev.classify(old, new), ev.UNCLASSIFIED)
    assert (change.attribute, change.old, change.new) == ("NullableYN", "true", "false")


def test_expandable_is_compared_once_both_versions_state_it():
    def version(number, expandable):
        return dd(number, [text_field("Property", "ListAgent", simple_type="Resource", source_model="Member",
                                      expandable=expandable)])
    assert ev.classify(version("2.1", None), version("2.2", True)) == ()
    change = only(ev.classify(version("2.2", True), version("2.3", False)), ev.UNCLASSIFIED)
    assert (change.attribute, change.old, change.new) == ("ExpandableYN", "true", "false")


def _gadget(number: str, **kw) -> DdVersion:
    return dd(number, [text_field("Gadget", "GadgetKey")], models=[Model("Gadget", **kw)])


def test_a_model_synonym_is_not_disallowed_so_adding_one_is_minor():
    """Certification flags a model a provider names by a model synonym, and the provider maps it to
    the standard model. Nobody has to remove anything, so both can stand side by side."""
    change = only(ev.classify(_gadget("2.2"), _gadget("2.3", synonyms=("Gizmo",))), ev.SYNONYM_ADDED)
    assert (change.element, change.new, change.level, change.breaking, change.coexistence) == (
        "Gadget", "Gizmo", ev.MINOR, False, ev.PARALLEL)
    removed = only(ev.classify(_gadget("2.2", synonyms=("Gizmo",)), _gadget("2.3")), ev.SYNONYM_REMOVED)
    assert (removed.level, removed.breaking) == (ev.MINOR, False)


def test_a_model_synonym_against_a_layout_that_cannot_state_one_is_still_minor():
    """The legacy layout has no Model tab. A model synonym is MINOR whether it is new or only newly
    written down, so the difference does not matter."""
    legacy = _gadget("2.1", synonyms=None)
    change = only(ev.classify(legacy, _gadget("2.2", synonyms=("Gizmo",))), ev.SYNONYM_ADDED)
    assert (change.element, change.new, change.level) == ("Gadget", "Gizmo", ev.MINOR)
    assert ev.classify(legacy, _gadget("2.2")) == ()


def test_a_model_type_change_is_a_type_change():
    change = only(ev.classify(_gadget("2.2"), _gadget("2.3", model_type="Shape")), ev.TYPE_CHANGE)
    assert (change.attribute, change.old, change.new, change.breaking) == ("ModelType", "Resource", "Shape", True)


def test_a_model_definition_is_compared_once_both_versions_state_one():
    assert ev.classify(_gadget("2.1"), _gadget("2.2", definition="Gadgets.")) == ()
    change = only(ev.classify(_gadget("2.2", definition="Gadgets."), _gadget("2.3", definition="Small gadgets.")),
                  ev.DEFINITION_CHANGE)
    assert (change.element, change.level) == ("Gadget", ev.PATCH)


def test_a_changed_model_key_is_unclassified_once_both_versions_state_it():
    assert ev.classify(_gadget("2.1"), _gadget("2.2", key_fields="GadgetKey")) == ()
    change = only(ev.classify(_gadget("2.2", key_fields="GadgetKey"), _gadget("2.3", key_fields="GadgetId")),
                  ev.UNCLASSIFIED)
    assert (change.attribute, change.old, change.new) == ("PrimaryKeyFieldKeys", "GadgetKey", "GadgetId")


def test_an_unknown_level_is_refused():
    with pytest.raises(ValueError):
        ev.release_level((_change(ev.ADD, "HUGE"),))
    with pytest.raises(ValueError):
        ev.minor_violations((_change(ev.ADD, "HUGE"),))


def test_a_lookup_status_row_records_a_lookup_status_change():
    old = dd("2.0", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status="Open")])
    new = dd("2.1", [enum_field("Property", "StreetSuffix", "StreetSuffix", lookup_status="Open with Enumerations")])
    rows = (ev.ChangeLogRow("Modification", "Field", model="Property", field="StreetSuffix", attribute="Lookup Status",
                            version="2.1"),)
    assert ev.changelog_problems(ev.classify(old, new), rows, "2.1") == ()


def test_a_row_about_an_attribute_the_classifier_does_not_compare_is_not_checked():
    same = [text_field("Property", "ListPrice")]
    rows = (ev.ChangeLogRow("Modification", "Field", model="Property", field="ListPrice", attribute="Property Type",
                            version="2.2"),)
    assert ev.changelog_problems(ev.classify(dd("2.1", same), dd("2.2", same)), rows, "2.2") == ()


def test_a_value_row_names_its_lookup():
    field = enum_field("Property", "Appliances", "Appliances", multi=True)
    old = dd("2.1", [field], [value("Appliances", "Oven")])
    new = dd("2.2", [field], [value("Appliances", "Oven"), value("Appliances", "Dishwasher")])
    rows = (ev.ChangeLogRow("Addition", "Lookup", model="Property", field="Appliances", lookup_name="Appliances",
                            lookup_value="Dishwasher", version="2.2"),)
    assert ev.changelog_problems(ev.classify(old, new), rows, "2.2") == ()


def test_a_replacement_is_recorded_as_an_addition_and_a_deprecation():
    old = dd("2.1", [text_field("Property", "LotSizeUnits")])
    new = dd("2.2", [text_field("Property", "LotSizeUnits", status="Deprecated", replaced_by="Property.LotSizeUnit"),
                     text_field("Property", "LotSizeUnit")])
    rows = (ev.ChangeLogRow("Addition", "Field", model="Property", field="LotSizeUnit", version="2.2"),
            ev.ChangeLogRow("Deprecation", "Field", model="Property", field="LotSizeUnits", version="2.2"))
    changes = ev.classify(old, new)
    assert ev.changelog_problems(changes, rows, "2.2") == ()
    assert ev.changelog_problems(changes, rows[:1], "2.2")


def test_a_move_candidate_needs_a_row_for_each_side():
    changes = ev.classify(dd("1.7", [text_field("Field", "DisplayName")]),
                          dd("2.0", [text_field("SocialMedia", "DisplayName")]))
    rows = (ev.ChangeLogRow("Deprecation", "Resource", model="Field", version="2.0"),
            ev.ChangeLogRow("Addition", "Resource", model="SocialMedia", version="2.0"),
            ev.ChangeLogRow("Addition", "Field", model="SocialMedia", field="DisplayName", version="2.0"))
    problems = ev.changelog_problems(changes, rows, "2.0")
    assert len(problems) == 1 and "Field.DisplayName" in problems[0]
    deprecation = ev.ChangeLogRow("Deprecation", "Field", model="Field", field="DisplayName", version="2.0")
    assert ev.changelog_problems(changes, (*rows, deprecation), "2.0") == ()


@pytest.mark.parametrize("named", ["PropertySubType", "PropertySubtype"])
def test_a_respelling_row_may_name_either_spelling(named):
    changes = ev.classify(dd("2.1", [text_field("Property", "PropertySubType")]),
                          dd("2.2", [text_field("Property", "PropertySubtype")]))
    rows = (ev.ChangeLogRow("Modification", "Field", model="Property", field=named, attribute="StandardName",
                            version="2.2"),)
    assert ev.changelog_problems(changes, rows, "2.2") == ()


@pytest.mark.parametrize("row", [
    ev.ChangeLogRow("Modification", "Field", model="Property", field="ListPrice", version="2.2"),
    ev.ChangeLogRow("Modification", "Field", model="Property", field="ListPrice", attribute="Colour", version="2.2"),
    ev.ChangeLogRow("Modification", "Field", model="Property", field="ListPrice", attribute="Definition",
                    version="next"),
    ev.ChangeLogRow("Modification", "Field", model="Property", field="ListPrice", attribute="Definition"),
    ev.ChangeLogRow("Edit", "Field", model="Property", field="ListPrice", attribute="Definition", version="2.2"),
    ev.ChangeLogRow("Modification", "Widget", model="Property", field="ListPrice", attribute="Definition",
                    version="2.2"),
    ev.ChangeLogRow("Modification", "Field", model="Property", attribute="Definition", version="2.2")])
def test_a_row_that_cannot_be_matched_to_any_change_is_a_problem(row):
    """No attribute, an attribute the Data Dictionary does not have, no version or an unreadable one,
    an unknown change or element type, or a field row that names no field."""
    same = [text_field("Property", "ListPrice")]
    assert ev.changelog_problems(ev.classify(dd("2.1", same), dd("2.2", same)), (row,), "2.2")


def test_two_blocks_for_one_version_are_a_problem():
    assert ev.considerations_problems(GOOD_BLOCK + "\n" + GOOD_BLOCK, "2.1")


def test_a_heading_bold_on_one_side_only_is_a_problem():
    assert ev.considerations_problems(GOOD_BLOCK.replace("DD 3.0 Considerations:", "**DD 3.0 Considerations:"), "2.1")


@pytest.mark.parametrize("future_version", ["3.1", "next", ""])
def test_a_link_names_a_major_version(future_version):
    assert ev.seeding_problems((ev.SeedLink("Rooms:Master Bedroom", "Rooms:Primary Bedroom", future_version),))


def test_a_link_listed_twice_is_a_problem():
    assert ev.seeding_problems((LINK, LINK))


def test_a_field_that_names_no_lookup_is_not_checked_for_its_status():
    version = dd("2.1", [text_field("Property", "SampleFlagYN", simple_type="Boolean", lookup_status="Open")])
    assert ev.lookup_status_problems(version) == ()


def test_a_field_with_a_lookup_and_no_status_needs_standard_values():
    version = dd("2.1", [enum_field("Property", "SampleKind", "SampleKind", lookup_status="")])
    assert [name for name, _ in ev.lookup_status_problems(version)] == ["SampleKind"]


# --- One version: names that collide, and Model rows against the fields and OData ----------------------


def test_two_values_in_one_lookup_that_compare_equal_are_a_collision():
    version = dd("2.2", [enum_field("Property", "SampleStatus", "SampleStatus")],
                 [value("SampleStatus", "Sample Value"), value("SampleStatus", "Sample-Value")])
    assert ev.name_collisions(version) == (("SampleStatus", ("Sample Value", "Sample-Value")),)


def test_two_fields_in_one_model_that_compare_equal_are_a_collision():
    version = dd("2.2", [text_field("Property", "SampleField"), text_field("Property", "Sample_Field")])
    assert ev.name_collisions(version) == (("Property", ("SampleField", "Sample_Field")),)


def test_the_known_collisions_are_not_reported():
    """The comparison drops a number's sign, so Etc/GMT+5 and Etc/GMT-5 compare equal; they are listed."""
    version = dd("2.2", [enum_field("Property", "TimeZone", "IanaTimeZoneValues")],
                 [value("IanaTimeZoneValues", "Etc/GMT+5"), value("IanaTimeZoneValues", "Etc/GMT-5")])
    assert ev.name_collisions(version) == ()


@pytest.mark.parametrize("version", ["1.7", "2.0", "2.1"])
def test_no_published_version_has_a_collision_beyond_the_known_ones(version):
    assert ev.name_collisions(_published(version)) == ()


def _keyed(model_type="Resource", key_fields="SampleKey", nullable=False, extra=()):
    fields = [text_field("Sample", "SampleKey", nullable=nullable), *extra]
    return dd("2.2", fields, models=[Model("Sample", model_type, key_fields=key_fields)])


def test_a_resource_with_a_key_that_cannot_be_null_has_no_problem():
    assert ev.model_problems(_keyed()) == ()


def test_a_resource_needs_a_key_because_an_odata_entity_type_must_have_one():
    assert "must have a key" in dict(ev.model_problems(_keyed(key_fields="")))["Sample"]


def test_a_shape_needs_no_key_but_may_name_one():
    assert ev.model_problems(_keyed("Shape", key_fields="")) == ()
    assert ev.model_problems(_keyed("Shape")) == ()


def test_a_key_must_be_one_of_the_models_fields():
    assert "SampleId, which is not one of its fields" in dict(ev.model_problems(_keyed(key_fields="SampleId")))["Sample"]


def test_a_key_cannot_be_null():
    assert "an OData key cannot" in dict(ev.model_problems(_keyed(nullable=None)))["Sample"]
    assert "an OData key cannot" in dict(ev.model_problems(_keyed(nullable=True)))["Sample"]


def test_a_modification_timestamp_cannot_be_null():
    stamp = Field(model="Sample", name="ModificationTimestamp", simple_type="Timestamp", nullable=True)
    assert "ModificationTimestamp can be null" in dict(ev.model_problems(_keyed(extra=(stamp,))))["Sample"]
    assert ev.model_problems(_keyed(extra=(replace(stamp, nullable=False),))) == ()


def test_a_model_row_and_the_fields_must_name_the_same_model():
    version = dd("2.2", [text_field("Gadgets", "GadgetKey", nullable=False)],
                 models=[Model("Gadget", key_fields="GadgetKey")])
    problems = dict(ev.model_problems(version))
    assert "a Model row with no fields" in problems["Gadget"]
    assert "which has no Model row" in problems["Gadgets"]


def test_a_layout_with_no_model_tab_has_no_model_problems():
    version = dd("2.1", [text_field("Sample", "SampleKey")], models=[Model("Sample", synonyms=None)])
    assert ev.model_problems(version) == ()


# --- Lookups merged, split and renamed: the values are carried, not paired with every lookup ---------


def _merge(old_values, new_values, unrelated=()):
    """SampleUseA and SampleUseB, each on its own field, merged into SampleUse. `unrelated` adds a
    lookup on a third field that gains values in the new version."""
    before = [enum_field("Property", "SampleUseA", "SampleUseA"), enum_field("Property", "SampleUseB", "SampleUseB")]
    after = [enum_field("Property", "SampleUseA", "SampleUse"), enum_field("Property", "SampleUseB", "SampleUse")]
    other = [enum_field("Property", "Gadget", "Gadget")] if unrelated else []
    old = dd("2.1", before + other, list(old_values) + [value("Gadget", "Gizmo")] * bool(unrelated))
    new = dd("2.2", after + other, list(new_values) + [value("Gadget", "Gizmo")] * bool(unrelated)
             + [value("Gadget", v) for v in unrelated])
    return ev.classify(old, new)


def _kinds(changes):
    return sorted({c.kind for c in changes})


def test_two_lookups_merged_into_one_are_one_change_and_their_values_are_the_union():
    changes = _merge([value("SampleUseA", "Other"), value("SampleUseA", "Widget"),
                      value("SampleUseB", "Other"), value("SampleUseB", "Sprocket")],
                     [value("SampleUse", "Other"), value("SampleUse", "Widget"), value("SampleUse", "Sprocket")])
    merge = only(changes, ev.LOOKUP_MERGE)
    assert (merge.element, merge.old, merge.new, merge.level, merge.breaking) == (
        "SampleUse", "SampleUseA, SampleUseB", "SampleUse", ev.MAJOR, True)
    assert _kinds(changes) == [ev.LOOKUP_CHANGE, ev.LOOKUP_MERGE]


def test_a_value_of_the_same_name_in_an_unrelated_lookup_is_an_addition_not_a_move():
    """The 1.7 to 2.0 case: Other left CurrentUse and PossibleUse, and eleven other lookups gained an
    Other. The merge accounts for the first; the others are additions in their own lookups."""
    changes = _merge([value("SampleUseA", "Other"), value("SampleUseB", "Other")], [value("SampleUse", "Other")],
                     unrelated=("Other",))
    assert ev.MOVE_CANDIDATE not in _kinds(changes)
    assert only(changes, ev.ADD).element == "Gadget:Other"


def test_definitions_carried_into_one_value_that_differ_have_to_be_merged():
    changes = _merge([value("SampleUseA", "Other", definition="Used now for something else."),
                      value("SampleUseB", "Other", definition="Could be used for something else.")],
                     [value("SampleUse", "Other", definition="Used now or could be used for something else.")])
    merged = only(changes, ev.DEFINITION_MERGE)
    assert merged.needs_review and merged.level == ev.PATCH
    assert merged.old == ("SampleUseA:Other: Used now for something else. | "
                          "SampleUseB:Other: Could be used for something else.")
    assert merged.new == "Used now or could be used for something else."


def test_definitions_that_agree_need_no_merge():
    same = "Something else."
    changes = _merge([value("SampleUseA", "Other", definition=same), value("SampleUseB", "Other", definition=same)],
                     [value("SampleUse", "Other", definition=same)])
    assert ev.DEFINITION_MERGE not in _kinds(changes) and ev.DEFINITION_CHANGE not in _kinds(changes)


def test_a_value_carried_under_a_new_spelling_is_a_respelling_for_review():
    changes = _merge([value("SampleUseA", "Sample-Value"), value("SampleUseB", "Sample-Value")],
                     [value("SampleUse", "Sample Value")])
    respelled = only(changes, ev.RECASE)
    assert (respelled.old, respelled.new, respelled.needs_review) == ("Sample-Value", "Sample Value", True)


def test_a_value_missing_from_the_union_is_a_removal_for_review():
    changes = _merge([value("SampleUseA", "Widget"), value("SampleUseB", "Sprocket")], [value("SampleUse", "Widget")])
    dropped = only(changes, ev.SOFT_DEPRECATE)
    assert (dropped.element, dropped.needs_review) == ("SampleUseB:Sprocket", True)


def test_one_lookup_split_into_two_is_one_change():
    old = dd("2.1", [enum_field("Property", "Gadget", "SampleKinds"), enum_field("Property", "Gizmo", "SampleKinds")],
             [value("SampleKinds", "Widget"), value("SampleKinds", "Sprocket")])
    new = dd("2.2", [enum_field("Property", "Gadget", "GadgetKinds"), enum_field("Property", "Gizmo", "GizmoKinds")],
             [value("GadgetKinds", "Widget"), value("GizmoKinds", "Sprocket")])
    changes = ev.classify(old, new)
    split = only(changes, ev.LOOKUP_SPLIT)
    assert (split.element, split.new) == ("SampleKinds", "GadgetKinds, GizmoKinds")
    assert ev.MOVE_CANDIDATE not in _kinds(changes) and ev.SOFT_DEPRECATE not in _kinds(changes)


def test_a_lookup_renamed_outright_carries_its_values():
    old = dd("2.1", [enum_field("Property", "Gadget", "SampleKinds")], [value("SampleKinds", "Widget")])
    new = dd("2.2", [enum_field("Property", "Gadget", "GadgetKinds")], [value("GadgetKinds", "Widget")])
    changes = ev.classify(old, new)
    renamed = only(changes, ev.LOOKUP_RENAME)
    assert (renamed.old, renamed.new, renamed.coexistence) == ("SampleKinds", "GadgetKinds", ev.CANNOT_COEXIST)
    assert _kinds(changes) == [ev.LOOKUP_CHANGE, ev.LOOKUP_RENAME]


def test_a_lookup_that_stays_is_not_a_succession():
    """A field that points at another lookup while its old one stays for other fields is a lookup
    change on that field only; the old lookup's values have not gone anywhere."""
    fields = [enum_field("Property", "Gadget", "SampleKinds"), enum_field("Property", "Gizmo", "SampleKinds")]
    old = dd("2.1", fields, [value("SampleKinds", "Widget"), value("GizmoKinds", "Widget")])
    new = dd("2.2", [fields[0], enum_field("Property", "Gizmo", "GizmoKinds")],
             [value("SampleKinds", "Widget"), value("GizmoKinds", "Widget")])
    assert _kinds(ev.classify(old, new)) == [ev.LOOKUP_CHANGE]


# --- Known answers on the published sheets -------------------------------------------------------------


def _published(version: str) -> DdVersion:
    """A published version, read from its generated JSON."""
    path = JSONS / f"dd-{version}.json"
    if not path.exists():
        pytest.skip(f"no dd-{version}.json in references/dd/json")
    return read_json(str(path), version)


def _published_sheet(version: str) -> DdVersion:
    path = SHEETS / f"RESODataDictionary-{version}.xlsx"
    if not path.exists():
        pytest.skip(f"no DD {version} sheet in references/dd")
    return read_sheet(str(path), version)


@pytest.mark.parametrize("version", ["1.7", "2.0", "2.1", "2.2"])
def test_a_published_version_reads_the_same_from_its_sheet_and_its_json(version):
    assert ev.classify(_published_sheet(version), _published(version)) == ()


# DD 2.1 changed LookupStatus on two existing fields, which is a type change. These are what the
# published 2.1 contains, recorded here so that any other breaking change fails the test. Whether they
# stay, as accepted, or are corrected in the sheet is open.
KNOWN_2_1_TYPE_CHANGES = frozenset({
    ("Property.StreetSuffix", "LookupStatus", "Open", "Open with Enumerations"),
    ("OUID.OrganizationSocialMediaType", "LookupStatus", "Open", "Open with Enumerations"),
})


def test_dd_2_0_to_2_1_breaks_nothing_but_two_known_lookup_status_changes():
    changes = ev.classify(_published("2.0"), _published("2.1"))
    found = {(c.element, c.attribute, c.old, c.new) for c in ev.minor_violations(changes)}
    assert found == KNOWN_2_1_TYPE_CHANGES


def test_dd_1_7_to_2_0_is_a_major_version():
    changes = ev.classify(_published("1.7"), _published("2.0"))
    assert ev.release_level(changes) == ev.MAJOR
    moved = {(c.element, c.old, c.new) for c in changes if c.kind == ev.LOOKUP_CHANGE}
    assert ("Property.CurrentUse", "CurrentUse", "CurrentOrPossibleUse") in moved
    assert ("Property.PossibleUse", "PossibleUse", "CurrentOrPossibleUse") in moved


def test_dd_1_7_to_2_0_merged_two_lookups_into_their_union():
    """CurrentUse and PossibleUse became CurrentOrPossibleUse: one merge, every old value carried, and
    no value of either paired with the other lookups that gained a value of the same name."""
    changes = ev.classify(_published("1.7"), _published("2.0"))
    merges = [(c.old, c.new) for c in changes if c.kind == ev.LOOKUP_MERGE]
    assert merges == [("CurrentUse, PossibleUse", "CurrentOrPossibleUse")]
    assert not [c for c in changes if c.kind == ev.SOFT_DEPRECATE and c.needs_review]
    assert not [c for c in changes if c.kind == ev.MOVE_CANDIDATE
                and c.old.split(":")[0] in ("CurrentUse", "PossibleUse")]


def test_dd_2_1_to_2_2_is_a_minor_version_with_no_breaking_change():
    """The guard for the DD 2.2 move to the Model, Field and Lookup layout. Skips until the 2.2 sheet
    is in references/dd."""
    changes = ev.classify(_published("2.1"), _published("2.2"))
    assert ev.minor_violations(changes) == ()
