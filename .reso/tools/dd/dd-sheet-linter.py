#!/usr/bin/env python3
"""
DD Sheet Linter — read-only validation of a RESO Data Dictionary XLSX sheet.

Port of the former dd-sheet-linter.js (openpyxl instead of SheetJS). This is the single read-only
validator for the DD sheets; lint-dd-sheet.py is its write-side counterpart (URL canonicalization +
whitespace normalization). The SimpleDataType/LookupStatus agreement check moved here from
lint-dd-sheet.py so all validation lives in one place.

Usage: python3 dd-sheet-linter.py <path-to-xlsx> [--prev <path-to-previous-xlsx>] [--release <version>]

Reads both layouts: the per-version layout (Fields and Lookups tabs, DD 1.7 to 2.1) and the version 2
layout (Model, Field and Lookup tabs, DD 2.2 onward). --release names the version the sheet is being
released as; checks 15 and 16 need it and are skipped without it.

Checks:
  1. Sheet structure (expected sheets + columns)
  2. PascalCase on all StandardNames
  3. No duplicate (Resource, FieldName) pairs
  4. No duplicate (LookupName, StandardLookupValue) pairs
  5. Unicode cleanliness (no BOM, NBSP, ZWSP, ZWNJ, ZWJ)
  6. Enumerated lookups define values (a non-Open LookupStatus requires at least one value)
  7. Deprecation tracking vs. previous version (warnings, not errors)
  8. Synonym collides with a StandardName on the same resource (synonyms are enforced per-resource)
  9. Version Info sheet has valid version
 10. No empty StandardName / StandardLookupValue cells in data rows
 11. SimpleDataType and LookupStatus agree (a field is an enumeration IFF its type is a String List)
 12. No text cell starts or ends with whitespace
 13. Model names (resources and shapes) and field names are OData simple identifiers
 14. A field's LookupName names its lookup exactly, and no two names differ only by case
 15. A name new in this release writes an acronym with one capital (Url, not URL)
 16. A row added in a version later than the release is Draft, and every row carries an ElementStatus

Exits non-zero if any errors are found.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path

from openpyxl import load_workbook

PASCAL_RE = re.compile(r"^[A-Z][a-zA-Z0-9]*$")
# RESO DD enumeration data types — only these legitimately carry a LookupStatus.
ENUM_DATA_TYPES = {"String List, Single", "String List, Multi"}
ZERO_WIDTH = {
    "﻿": "BOM (U+FEFF)",
    " ": "NBSP (U+00A0)",
    "​": "ZWSP (U+200B)",
    "‌": "ZWNJ (U+200C)",
    "‍": "ZWJ (U+200D)",
}


def sheet_to_dicts(ws) -> list[dict]:
    """Row 1 is the header; each data row becomes a dict that omits empty cells."""
    rows = ws.iter_rows()
    header = [cell.value for cell in next(rows)]
    out = []
    for row in rows:
        record = {}
        for key, cell in zip(header, row):
            if key is not None and cell.value is not None:
                record[key] = cell.value
        out.append(record)
    return out


def type_status_warnings(fields_data, field_name_col="StandardName", resource_col="ResourceName") -> list[str]:
    """SimpleDataType and LookupStatus must agree: a field is an enumeration IF AND ONLY IF its data
    type is 'String List, Single/Multi'. Flags both directions of disagreement —
      (a) a LookupStatus on a non-enumeration type — e.g. BuiltPre1978YN (a Boolean carrying 'Open',
          fixed by clearing the status) or HistoryTransactional.ClassName (a String that should be
          'String List, Single', fixed by correcting the type); and
      (b) an enumeration data type carrying no LookupStatus.
    Warnings are qualified by Resource.Field because a field name (e.g. ClassName) can appear on many
    resources with differing rows. Returns the warning messages; the caller decides severity."""
    out = []
    for row in fields_data:
        field_name = row.get(field_name_col)
        if not field_name:
            continue
        data_type = row.get("SimpleDataType")
        lookup_status = row.get("LookupStatus")
        resource = row.get(resource_col)
        label = f"{resource}.{field_name}" if resource else str(field_name)
        is_enum_type = str(data_type) in ENUM_DATA_TYPES
        has_status = lookup_status not in (None, "")
        if has_status and not is_enum_type:
            out.append(
                f"{label}: SimpleDataType={data_type!r} carries LookupStatus={lookup_status!r} "
                f"but is not an enumeration data type"
            )
        elif is_enum_type and not has_status:
            out.append(
                f"{label}: SimpleDataType={data_type!r} is an enumeration data type "
                f"but carries no LookupStatus"
            )
    return out


def empty_enumeration_errors(
    fields_data,
    lookups_data,
    lookup_name_col="LookupName",
    lookup_value_col="StandardLookupValue",
    status_col="LookupStatus",
) -> list[str]:
    """A field binds to a LookupName; that name need not match the field's own name, and RESO reuses
    (or a vendor re-scopes) a value set across fields, so a LookupName matching a field name is not an
    invariant. The real rule: a status that NAMES enumerations must define at least one. Any status
    other than a bare 'Open' -- 'Open with Enumerations', 'Locked with Enumerations' -- requires a
    value; an "Open with Enumerations" enum with no enumerations is self-contradictory (it is not, in
    fact, open WITH enumerations). Bare 'Open' is skipped: those enums are fully provider-defined and
    legitimately carry no RESO values.

    Deliberately stricter than the runtime cert gate, and not in conflict with it. reso-tools'
    dd-metadata-checks.ts intentionally does NOT implement a runtime "MUST contain at least one standard
    lookup" rule (see its module header) because that rule is "incompatible with open enums that carry
    no standard values" -- i.e. bare 'Open', which this check also exempts. The runtime leaves unchecked
    a PROVIDER shipping no values; this check guards the DD SHEET declaring an enumerated status with an
    empty value set before it ever ships. Different layer, different subject.

    Returns one message per offending LookupName (deduplicated); the caller decides severity."""
    with_values = {
        row.get(lookup_name_col)
        for row in lookups_data
        if row.get(lookup_name_col) and row.get(lookup_value_col)
    }
    seen: set = set()
    out: list[str] = []
    for row in fields_data:
        name = row.get(lookup_name_col)
        status = row.get(status_col)
        if not name or not status or str(status).strip() == "Open":
            continue
        if name in seen:
            continue
        seen.add(name)
        if name not in with_values:
            out.append(f'Lookup "{name}" is declared "{status}" but defines no values')
    return out


def synonym_collisions(
    fields_data, field_name_col="StandardName", resource_col="ResourceName", synonym_col="Synonyms"
) -> list[str]:
    """Field synonyms are enforced PER RESOURCE (Commander DataDictionary.java:
    container.getFieldMap(resourceName).containsKey(synonym)), so a synonym conflicts only when it is
    also a StandardName on the SAME resource. A cross-resource match is not a conflict and must not be
    flagged: e.g. Member.SourceSystemMemberKey lists SourceSystemAgentKey as a synonym, and
    Showing.SourceSystemAgentKey is a legitimate standard field on a different resource. Returns one
    message per same-resource collision; the caller decides severity."""
    names_by_resource: dict = {}
    for row in fields_data:
        resource = row.get(resource_col)
        name = row.get(field_name_col)
        if resource and name:
            names_by_resource.setdefault(resource, set()).add(name)
    out: list[str] = []
    for row in fields_data:
        synonyms = row.get(synonym_col)
        if not isinstance(synonyms, str):
            continue
        resource = row.get(resource_col)
        field = row.get(field_name_col)
        same_resource = names_by_resource.get(resource, set())
        for syn in (s.strip() for s in synonyms.split(",")):
            if syn and syn != field and syn in same_resource:
                out.append(f'Synonym "{syn}" for {resource}.{field} is also a StandardName on {resource}')
    return out


# OData 4.01 CSDL, SimpleIdentifier: a letter or underscore, then letters, digits or underscores, at
# most 128 characters. https://docs.oasis-open.org/odata/odata/v4.01/odata-v4.01-part3-csdl.html
SIMPLE_IDENTIFIER_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]{0,127}$")
# Two or more capitals in a row. In a name, an acronym is written as a word with one capital
# (Url, Mls, Id), so a run of capitals marks an acronym written in capitals.
CAPITAL_RUN_RE = re.compile(r"[A-Z]{2,}")
# The capitals of an acronym, leaving the capital that starts the next word: MLSId -> Mls + Id.
ACRONYM_RE = re.compile(r"[A-Z]{2,}(?=[A-Z][a-z]|[^A-Za-z]|$)")
# The Yes/No suffix keeps its two capitals.
YES_NO_SUFFIX = "YN"
# Identifier columns per tab, for checks 14 and 15.
IDENTIFIER_COLUMNS = {
    "Model": ("ModelName",),
    "Field": ("StandardName", "LookupName"),
    "Lookup": ("LookupName",),
}


def version_key(value) -> tuple:
    """'2.1', 2.1 and ' 2.1 ' all read as (2, 1); a blank or unreadable version reads as ()."""
    text = "" if value is None else str(value).strip()
    try:
        return tuple(int(part) for part in text.split("."))
    except ValueError:
        return ()


def row_spans(rows: list[int]) -> str:
    """[2, 3, 4, 7] -> 'rows 2-4, 7'; a single row -> 'row 7'."""
    rows = sorted(rows)
    parts, start, prev = [], rows[0], rows[0]
    for r in rows[1:] + [None]:
        if r is not None and r == prev + 1:
            prev = r
            continue
        parts.append(str(start) if start == prev else f"{start}-{prev}")
        if r is not None:
            start = prev = r
    return ("rows " if len(rows) > 1 else "row ") + ", ".join(parts)


def edge_whitespace_cells(ws, sheet_name) -> list[str]:
    """No value in the Data Dictionary starts or ends with whitespace: a name, a value, a definition
    or any other text. One message per distinct (column, value), with the rows it is on."""
    rows = ws.iter_rows(values_only=True)
    header = [str(c).strip() if c is not None else "" for c in next(rows)]
    found: dict = {}
    for r, row in enumerate(rows, start=2):
        for col, val in zip(header, row):
            if isinstance(val, str) and val != val.strip():
                found.setdefault((col, val), []).append(r)
    return [
        f"{sheet_name} {col or '(no header)'} {val!r} starts or ends with whitespace ({row_spans(rs)})"
        for (col, val), rs in sorted(found.items(), key=lambda kv: kv[1][0])
    ]


def simple_identifier_errors(rows, cols, sheet_name) -> list[str]:
    """Model names, resources and shapes alike, and field names are OData structural names, so each
    must be a SimpleIdentifier. One message per distinct invalid value."""
    bad: dict = {}
    for row in rows:
        for col in cols:
            val = row.get(col)
            if val is None or str(val) == "":
                continue
            if not SIMPLE_IDENTIFIER_RE.match(str(val)):
                bad.setdefault((col, str(val)), 0)
                bad[(col, str(val))] += 1
    return [
        f"{sheet_name} {col} {val!r} is not an OData simple identifier ({n} row{'s' if n > 1 else ''})"
        for (col, val), n in sorted(bad.items())
    ]


def _fold(name) -> str:
    return str(name).strip().lower()


def lookup_name_mismatches(
    fields_data,
    lookups_data,
    lookup_name_col="LookupName",
    lookup_value_col="StandardLookupValue",
    status_col="LookupStatus",
    field_name_col="StandardName",
    resource_col="ResourceName",
) -> list[str]:
    """A field with standard values joins its lookup on the exact LookupName. When the exact name has
    no values but a spelling that differs only in case or surrounding spaces does, the field points at
    the wrong name: the join finds nothing and the field looks empty. Bare 'Open' fields are skipped:
    their LookupName names the provider's own list."""
    with_values = {
        str(row.get(lookup_name_col))
        for row in lookups_data
        if row.get(lookup_name_col) and row.get(lookup_value_col)
    }
    by_fold: dict = {}
    for name in with_values:
        by_fold.setdefault(_fold(name), set()).add(name)
    out = []
    for row in fields_data:
        name = row.get(lookup_name_col)
        status = row.get(status_col)
        if not name or not status or str(status).strip() == "Open" or str(name) in with_values:
            continue
        near = sorted(by_fold.get(_fold(name), set()) - {str(name)})
        if near:
            out.append(
                f"{row.get(resource_col)}.{row.get(field_name_col)} has LookupName {str(name)!r}, "
                f"which names no lookup; the Lookup tab has {', '.join(repr(n) for n in near)}"
            )
    return out


def identifier_occurrences(tabs: dict, release) -> dict:
    """Every identifier in the sheet, with where it occurs, split into rows new in this release
    (AddedInVersion at or after it) and earlier rows. Without a release every row counts as earlier.
    Names are compared after trimming; check 12 reports the whitespace."""
    cut = version_key(release) if release else None
    occ: dict = {}
    for tab, rows in tabs.items():
        for row in rows:
            added = version_key(row.get("AddedInVersion"))
            is_new = bool(cut) and bool(added) and added >= cut
            for col in IDENTIFIER_COLUMNS.get(tab, ()):
                val = row.get(col)
                if val is None or not str(val).strip():
                    continue
                name = str(val).strip()
                if tab == "Field" and col == "StandardName":
                    where = f"{row.get('ModelName')}.{name}"
                elif tab == "Field":
                    where = f"LookupName on {row.get('ModelName')}.{row.get('StandardName')}"
                else:
                    where = f"{tab} {name}"
                entry = occ.setdefault(name, {"new": [], "new_refs": [], "earlier": []})
                # A new field that points at a lookup is a reference to the name, not a new use of it.
                kind = "earlier" if not is_new else ("new_refs" if tab == "Field" and col == "LookupName" else "new")
                entry[kind].append(where)
    return occ


def _sample(wheres: list[str], limit: int = 3) -> str:
    unique = list(dict.fromkeys(wheres))
    shown = ", ".join(unique[:limit])
    return shown + (f" and {len(unique) - limit} more" if len(unique) > limit else "")


def case_only_collisions(occ: dict) -> tuple[list[str], list[str]]:
    """OData names are case-sensitive and people are not, so two names that differ only by case are
    two names that read as one. An error when either spelling is new in this release, a warning when
    both were published before it (changing a published name's case is a rename)."""
    groups: dict = {}
    for name in occ:
        groups.setdefault(name.lower(), []).append(name)
    errors, warnings = [], []
    for _, names in sorted(groups.items()):
        if len(names) < 2:
            continue
        names = sorted(names)
        msg = "Names differ only by case: " + "; ".join(
            f"{n} ({_sample(occ[n]['new'] + occ[n]['new_refs'] + occ[n]['earlier'])})" for n in names
        )
        (errors if any(not occ[n]["earlier"] for n in names) else warnings).append(msg)
    return errors, warnings


def acronym_form(name: str) -> str:
    """The one-capital form of a name: ExampleMLSId -> ExampleMlsId, MediaURL -> MediaUrl. The Yes/No
    suffix keeps its capitals."""
    body, suffix = (name[: -len(YES_NO_SUFFIX)], YES_NO_SUFFIX) if name.endswith(YES_NO_SUFFIX) else (name, "")
    return ACRONYM_RE.sub(lambda m: m.group(0)[0] + m.group(0)[1:].lower(), body) + suffix


def acronym_findings(occ: dict) -> tuple[list[str], list[str]]:
    """A name new in this release writes each acronym as a word with one capital. An error when the
    name itself is new; a warning when a new element reuses a name published before the convention
    (Property.ListAgentAOR), since following the convention there would give one field two spellings.
    A new field that points at a published lookup is not flagged: it has to use the lookup's name."""
    errors, warnings = [], []
    for name, where in sorted(occ.items()):
        if acronym_form(name) == name or not (where["new"] or where["new_refs"]):
            continue
        if where["earlier"]:
            if not where["new"]:
                continue
            warnings.append(
                f"{_sample(where['new'])}: new, and reuses the published name {name} "
                f"(convention form {acronym_form(name)}; published on {_sample(where['earlier'])})"
            )
        else:
            errors.append(f"New name {name} ({_sample(where['new'] + where['new_refs'])}) writes an acronym in capitals; "
                          f"the convention form is {acronym_form(name)}")
    return errors, warnings


def status_version_errors(rows, release, label, sheet_name) -> list[str]:
    """A row added in a version later than the release is not part of it yet, so it is Draft. Every
    row carries an ElementStatus. One message per (status, AddedInVersion) group, naming the rows."""
    if not release:
        return []
    cut = version_key(release)
    groups: dict = {}
    for row in rows:
        status = str(row.get("ElementStatus") or "").strip()
        added = version_key(row.get("AddedInVersion"))
        if not status:
            groups.setdefault(("no ElementStatus", row.get("AddedInVersion")), []).append(label(row))
        elif added and added > cut and status != "Draft":
            groups.setdefault((status, row.get("AddedInVersion")), []).append(label(row))
    out = []
    for (status, added), labels in sorted(groups.items(), key=lambda kv: str(kv[0])):
        if status == "no ElementStatus":
            out.append(f"{sheet_name}: {len(labels)} row(s) with no ElementStatus (AddedInVersion {added}): {_sample(labels, 5)}")
        else:
            out.append(f"{sheet_name}: {len(labels)} row(s) added in {added}, after {release}, are {status}, not Draft: {_sample(labels, 5)}")
    return out


def main() -> None:
    args = sys.argv[1:]
    if not args:
        print("Usage: dd-sheet-linter.py <path-to-xlsx> [--prev <path-to-previous-xlsx>] [--release <version>]")
        sys.exit(0)

    sheet_path = args[0]
    prev_path = args[args.index("--prev") + 1] if "--prev" in args else None
    release = args[args.index("--release") + 1] if "--release" in args else None

    errors: list[tuple[str, str]] = []
    warnings: list[tuple[str, str]] = []
    info: list[tuple[str, str]] = []
    add_error = lambda check, msg: errors.append((check, msg))
    add_warning = lambda check, msg: warnings.append((check, msg))
    add_info = lambda check, msg: info.append((check, msg))

    wb = load_workbook(Path(sheet_path).resolve(), read_only=True, data_only=True)
    prev_wb = load_workbook(Path(prev_path).resolve(), read_only=True, data_only=True) if prev_path else None

    # ── 1. Sheet structure ──
    # The version 2 layout (DD 2.2 onward) has Model, Field and Lookup tabs; the per-version layout
    # (DD 1.7 to 2.1) has Fields and Lookups.
    v2 = all(name in wb.sheetnames for name in ("Model", "Field", "Lookup"))
    if v2:
        fields_tab, lookups_tab = "Field", "Lookup"
        if "Change Log" not in wb.sheetnames:
            add_warning("structure", "Missing optional sheet: Change Log")
    else:
        fields_tab, lookups_tab = "Fields", "Lookups"
        EXPECTED_MINIMAL = ["Fields", "Lookups"]
        EXPECTED_FULL = ["Fields", "Lookups", "Changes", "Summary of Changes", "Version Info"]
        for name in EXPECTED_MINIMAL:
            if name not in wb.sheetnames:
                add_error("structure", f"Missing required sheet: {name}")
        for name in EXPECTED_FULL:
            if name not in wb.sheetnames:
                add_warning("structure", f"Missing optional sheet: {name}")

        if "Fields" not in wb.sheetnames or "Lookups" not in wb.sheetnames:
            print("Cannot proceed without Fields and Lookups sheets (or Model, Field and Lookup sheets).")
            sys.exit(1)

    fields_data = sheet_to_dicts(wb[fields_tab])
    lookups_data = sheet_to_dicts(wb[lookups_tab])
    models_data = sheet_to_dicts(wb["Model"]) if v2 else []

    add_info("counts", f"Fields: {len(fields_data)} rows")
    add_info("counts", f"Lookups: {len(lookups_data)} rows")

    # ── Column name detection ──
    # Column presence comes from the union of all rows: sheet_to_dicts omits empty cells, so a blank
    # value in the first data row must not hide a column (e.g. an empty LookupStatus on row 1 would
    # otherwise gate off the agreement check).
    field_headers = {key for row in fields_data for key in row}
    lookup_headers = {key for row in lookups_data for key in row}

    def pick(headers, *candidates, default=None):
        for c in candidates:
            if c in headers:
                return c
        return default

    field_name_col = pick(field_headers, "StandardName", "FieldName", default="StandardName")
    resource_col = pick(field_headers, "ModelName", "ResourceName", "Resource", default="ResourceName")
    lookup_name_col = pick(lookup_headers, "LookupName", default="LookupName")
    lookup_value_col = pick(lookup_headers, "StandardLookupValue", "LookupDisplayName", default="StandardLookupValue")
    synonym_col = pick(field_headers, "Synonyms")

    # ── 2. PascalCase ──
    all_field_names = set()
    for row in fields_data:
        name = row.get(field_name_col)
        if not name:
            continue
        all_field_names.add(name)
        if not PASCAL_RE.match(str(name)):
            add_error("pascal-case", f'Field "{name}" is not PascalCase')

    # ── 3. Duplicate fields ──
    field_pairs = set()
    for row in fields_data:
        resource = row.get(resource_col)
        name = row.get(field_name_col)
        if not resource or not name:
            continue
        key = f"{resource}.{name}"
        if key in field_pairs:
            add_error("duplicate-field", f"Duplicate field: {key}")
        field_pairs.add(key)

    # ── 4. Duplicate lookups ──
    lookup_pairs = set()
    for row in lookups_data:
        name = row.get(lookup_name_col)
        value = row.get(lookup_value_col)
        if not name or not value:
            continue
        key = f"{name}.{value}"
        if key in lookup_pairs:
            add_error("duplicate-lookup", f"Duplicate lookup: {key}")
        lookup_pairs.add(key)

    # ── 5. Unicode cleanliness ──
    def check_unicode(ws, sheet_name):
        for r, row in enumerate(ws.iter_rows(), start=1):
            for c, cell in enumerate(row, start=1):
                val = cell.value
                if not isinstance(val, str):
                    continue
                for ch, label in ZERO_WIDTH.items():
                    if ch in val:
                        add_warning("unicode", f"{label} in {sheet_name} row {r}, col {c}")

    data_tabs = (["Model"] if v2 else []) + [fields_tab, lookups_tab]
    for tab in data_tabs:
        check_unicode(wb[tab], tab)

    # ── 6. Enumerated lookups must define values ──
    # There is no rule that a LookupName matches a field name (RESO shares sets across fields, and a
    # vendor may re-scope them), so name matching would be a false signal. The real invariant: a
    # non-"Open" LookupStatus must carry at least one value.
    for msg in empty_enumeration_errors(fields_data, lookups_data, lookup_name_col, lookup_value_col):
        add_error("empty-enumeration", msg)

    # ── 7. Deprecation tracking vs. previous version ──
    if prev_wb is not None and "Fields" in prev_wb.sheetnames:
        prev_fields = sheet_to_dicts(prev_wb["Fields"])
        prev_field_names = {row.get(field_name_col) for row in prev_fields if row.get(field_name_col)}
        removed = [n for n in prev_field_names if n not in all_field_names]
        added = [n for n in all_field_names if n not in prev_field_names]
        if removed:
            shown = ", ".join(str(n) for n in removed[:10]) + ("..." if len(removed) > 10 else "")
            add_warning("deprecation", f"{len(removed)} field(s) removed (deprecated): {shown}")
        if added:
            shown = ", ".join(str(n) for n in added[:10]) + ("..." if len(added) > 10 else "")
            add_info("additions", f"{len(added)} field(s) added: {shown}")

        if "Lookups" in prev_wb.sheetnames:
            prev_lookups = sheet_to_dicts(prev_wb["Lookups"])
            prev_keys = {
                f"{r.get(lookup_name_col)}.{r.get(lookup_value_col)}"
                for r in prev_lookups
                if r.get(lookup_name_col) and r.get(lookup_value_col)
            }
            curr_keys = {
                f"{r.get(lookup_name_col)}.{r.get(lookup_value_col)}"
                for r in lookups_data
                if r.get(lookup_name_col) and r.get(lookup_value_col)
            }
            removed_l = [k for k in prev_keys if k not in curr_keys]
            added_l = [k for k in curr_keys if k not in prev_keys]
            if removed_l:
                shown = ", ".join(removed_l[:5]) + ("..." if len(removed_l) > 5 else "")
                add_warning("deprecation", f"{len(removed_l)} lookup(s) removed: {shown}")
            if added_l:
                shown = ", ".join(added_l[:5]) + ("..." if len(added_l) > 5 else "")
                add_info("additions", f"{len(added_l)} lookup(s) added: {shown}")

    # ── 8. Synonym collides with a StandardName on the same resource ──
    # Synonyms are enforced per-resource, so a synonym is only a conflict when it is also a
    # StandardName on the SAME resource. A cross-resource match is not a conflict (see synonym_collisions).
    if synonym_col:
        for msg in synonym_collisions(fields_data, field_name_col, resource_col, synonym_col):
            add_warning("synonym-collision", msg)

    # ── 9. Version Info ──
    if "Version Info" in wb.sheetnames:
        if not sheet_to_dicts(wb["Version Info"]):
            add_warning("version", "Version Info sheet is empty")

    # ── 10. No empty StandardName / StandardLookupValue ──
    empty_name = sum(1 for row in fields_data if not str(row.get(field_name_col) or "").strip())
    if empty_name:
        add_error("empty-name", f"{empty_name} field row(s) with empty StandardName")
    empty_lookup = sum(1 for row in lookups_data if not str(row.get(lookup_value_col) or "").strip())
    if empty_lookup:
        add_error("empty-lookup", f"{empty_lookup} lookup row(s) with empty StandardLookupValue")

    # ── 11. SimpleDataType / LookupStatus agreement ──
    if "SimpleDataType" in field_headers and "LookupStatus" in field_headers:
        for msg in type_status_warnings(fields_data, field_name_col, resource_col):
            add_warning("type-status-agreement", msg)

    # ── 12. No leading or trailing whitespace in any text cell ──
    for tab in data_tabs:
        for msg in edge_whitespace_cells(wb[tab], tab):
            add_error("edge-whitespace", msg)

    # ── 13. OData simple identifiers ──
    if v2:
        for msg in simple_identifier_errors(models_data, ["ModelName"], "Model"):
            add_error("simple-identifier", msg)
    for msg in simple_identifier_errors(
        fields_data, [c for c in (resource_col, field_name_col, "SourceModelName", "SourceResource") if c in field_headers], fields_tab
    ):
        add_error("simple-identifier", msg)

    # ── 14. LookupName resolves exactly; no names that differ only by case ──
    for msg in lookup_name_mismatches(
        fields_data, lookups_data, lookup_name_col, lookup_value_col, "LookupStatus", field_name_col, resource_col
    ):
        add_error("lookup-name", msg)
    tabs = {"Model": models_data, "Field": fields_data, "Lookup": lookups_data} if v2 else {
        "Field": [{**r, "ModelName": r.get(resource_col)} for r in fields_data],
        "Lookup": lookups_data,
    }
    occ = identifier_occurrences(tabs, release)
    case_errors, case_warnings = case_only_collisions(occ)
    for msg in case_errors:
        add_error("case-only", msg)
    for msg in case_warnings:
        add_warning("case-only", msg)

    # ── 15. New names write acronyms with one capital ──
    acronym_errors, acronym_warnings = acronym_findings(occ)
    for msg in acronym_errors:
        add_error("new-name-acronym", msg)
    for msg in acronym_warnings:
        add_warning("new-name-acronym", msg)

    # ── 16. Rows added after the release are Draft; every row has an ElementStatus ──
    if release and "ElementStatus" in field_headers:
        for msg in status_version_errors(
            fields_data, release, lambda r: f"{r.get(resource_col)}.{r.get(field_name_col)}", fields_tab
        ):
            add_error("status-version", msg)
    if release and "ElementStatus" in lookup_headers:
        for msg in status_version_errors(
            lookups_data, release, lambda r: f"{r.get(lookup_name_col)}:{r.get(lookup_value_col)}", lookups_tab
        ):
            add_error("status-version", msg)
    if release:
        blank = sum(1 for r in fields_data + lookups_data if not version_key(r.get("AddedInVersion")))
        if blank:
            add_info("added-in-version", f"{blank} Field and Lookup row(s) with no AddedInVersion")

    # ── Report ──
    print("\n╔══════════════════════════════════════════╗")
    print("║         DD Sheet Linter Report           ║")
    print("╚══════════════════════════════════════════╝\n")
    print(f"File: {sheet_path}")
    if prev_path:
        print(f"Prev: {prev_path}")
    print()

    if info:
        print("ℹ  Info:")
        for check, msg in info:
            print(f"   [{check}] {msg}")
        print()
    if warnings:
        print(f"⚠  Warnings ({len(warnings)}):")
        for check, msg in warnings:
            print(f"   [{check}] {msg}")
        print()
    if errors:
        print(f"✗  Errors ({len(errors)}):")
        for check, msg in errors:
            print(f"   [{check}] {msg}")
        print()

    if not errors and not warnings:
        print("✓  All checks passed.\n")
    elif not errors:
        print(f"✓  No errors. {len(warnings)} warning(s).\n")
    else:
        print(f"✗  {len(errors)} error(s), {len(warnings)} warning(s).\n")
        sys.exit(1)


if __name__ == "__main__":
    main()
