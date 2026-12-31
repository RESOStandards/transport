"""
One shape for a Data Dictionary version, whatever sheet layout or JSON shape it was read from.

Two layouts exist:

  legacy (DD 1.7 to 2.1)   one sheet per version; tabs Fields and Lookups; ResourceName
  v2     (DD 2.2 onward)   one cumulative sheet; tabs Model, Field and Lookup; ModelName and
                           AddedInVersion on every row

Everything that compares versions (the change classifier, the minor-version guard, the linters)
reads this shape, never a sheet directly. That keeps a layout change from looking like a change to
the standard: the same element read from either layout must come out equal.

The break test runs on the generated JSON, because that is what consumers read. Two JSON shapes
exist, matching the two layouts: the legacy dd-{ver}.json (resources, fields, lookups) and, from DD
2.2, one array per tab with one object per row and one property per column. Reading the sheet is
the control: the same version read from its sheet and from its JSON must come out equal, or the
generator lost or changed something.

How values are read:

  Text         Trimmed. No Data Dictionary value starts or ends with whitespace, and the sheet linter
               reports any that a sheet carries, so a stray space does not make another element. A
               number or TRUE/FALSE cell reads as the generator writes it: 50.0 as "50", TRUE as "true".
  Versions     Compared as numbers: "1.7.0" is "1.7", and "2.10" is later than "2.9". A cell holding
               the number 2.1 reads as "2.1", so a version such as 2.10 has to be stored as text.
  Collections  A field holds more than one value when CollectionYN is TRUE or its SimpleDataType says
               so (String List, Multi and Collection), so both layouts read the same.
  Synonyms     A comma-separated list. Only commas separate names: a semicolon can belong to an HTML
               entity inside a name.
  Nullable     In the v2 layout every field is nullable unless NullableYN is FALSE; a blank cell is
               the OData default, nullable. The legacy layout has no NullableYN column, so it states
               nothing, and reads as None. Its generated JSON marks every field nullable because
               nothing said otherwise, so it also reads as None, unless a field says false.
  Duplicates   Two rows for one element in one version are refused, never resolved by picking one.
               The sheet linter reports them; fix the sheet first.
  Rows         A row with no name is skipped when it is empty and refused when it holds anything else.

A v2 row describes its element as the sheet stands now: reading a later sheet as an earlier version
gives the elements that version had, with the attributes the later sheet gives them.

A legacy JSON field carries an OData type rather than a SimpleDataType, so the reader maps the type
back the way the generator mapped it forward. Two cases look alike in that JSON: an enumeration with
no LookupName, and a String field with a LookupStatus. Both read back as String. Neither occurs in a
published version, and the control reports it if one ever does.

No layout carries a replacement link yet, so `replaced_by` is never read from a sheet or JSON. The
classifier honors it when a later layout, or a caller, supplies it.

Usage (library only):

    from dd_model import read_json, read_sheet
    dd = read_json("references/dd/json/dd-2.1.json", "2.1")
    control = read_sheet("references/dd/RESODataDictionary-2.1.xlsx", "2.1")
"""

from __future__ import annotations

import json
import re
from collections.abc import Callable, Iterable, Mapping
from dataclasses import dataclass, replace
from pathlib import Path

from openpyxl import load_workbook

LEGACY = "legacy"
V2 = "v2"

LEGACY_TABS = ("Fields", "Lookups")
V2_TABS = ("Model", "Field", "Lookup")

# DD SimpleDataType values that hold more than one value.
MULTI_VALUE_TYPES = frozenset({"String List, Multi", "Collection"})

# The legacy JSON names an enumeration's type with this prefix and its LookupName.
ENUM_TYPE_PREFIX = "org.reso.metadata.enums."
STANDARD_NAME = "RESO.OData.Metadata.StandardName"
DESCRIPTION = "Core.Description"
LEGACY_ODATA_VALUE = "RESO.OData.Metadata.LegacyODataValue"
SYNONYMS = "RESO.OData.Metadata.Synonyms"

# The generator's SimpleDataType to OData type mapping, reversed. Number and Decimal both become
# Edm.Decimal, and the Data Dictionary uses only Number, so Edm.Decimal reads back as Number.
_SIMPLE_TYPE_FROM_EDM = {
    "Edm.Boolean": "Boolean",
    "Edm.Date": "Date",
    "Edm.DateTimeOffset": "Timestamp",
    "Edm.Decimal": "Number",
    "Edm.NavigationProperty": "Resource",
    "Edm.String": "String",
}
# The generator writes Edm.Int64 for the Integer type and for these Number fields.
_INT64_NUMBER_FIELDS = frozenset({"EntityEventSequence"})
_MODEL_TYPES_FROM_JSON = {"EntityType": "Resource", "ComplexType": "Shape"}

_VERSION = re.compile(r"\d+(?:\.\d+)*")
_TRUE = frozenset({"true", "yes", "y", "1"})
_FALSE = frozenset({"false", "no", "n", "0"})


@dataclass(frozen=True)
class Model:
    """A Resource (an OData entity) or, from DD 2.2, a Shape (an OData complex type)."""

    name: str
    model_type: str = "Resource"
    added_in: str = ""
    status: str = ""
    definition: str = ""
    # Alternate names for this model, from the Model tab's Synonyms column. Not disallowed:
    # certification flags a model a provider names by one, and the provider maps it to the standard
    # model. None where the layout cannot state them: the legacy layout has no Model tab, so its
    # models' synonyms are unknown, which is not the same as having none.
    synonyms: tuple[str, ...] | None = ()
    # PrimaryKeyFieldKeys and ModificationTimestampFieldKey, as written. Blank where the layout
    # cannot state them, as in the legacy layout.
    key_fields: str = ""
    timestamp_field: str = ""

    @property
    def key(self) -> str:
        return self.name


@dataclass(frozen=True)
class Field:
    """One field of one model. `simple_type` is the DD SimpleDataType, verbatim."""

    model: str
    name: str
    simple_type: str
    lookup_name: str = ""
    lookup_status: str = ""
    collection: bool = False
    source_model: str = ""
    display_name: str = ""
    definition: str = ""
    status: str = ""
    replaced_by: str = ""
    added_in: str = ""
    # Disallowed alternate names for this field, from the Synonyms column.
    synonyms: tuple[str, ...] = ()
    # Whether the field may be null, from NullableYN; None where the layout cannot say. See the
    # module notes.
    nullable: bool | None = True
    # Whether a navigation field may be expanded, from ExpandableYN; None where nothing says.
    expandable: bool | None = None

    @property
    def key(self) -> str:
        return f"{self.model}.{self.name}"


@dataclass(frozen=True)
class LookupValue:
    """One standard value of one lookup. `value` is the StandardLookupValue."""

    lookup_name: str
    value: str
    legacy_odata_value: str = ""
    definition: str = ""
    status: str = ""
    replaced_by: str = ""
    added_in: str = ""
    # Alternate names for this value, from the Synonyms column. Unlike a field's, they are allowed.
    synonyms: tuple[str, ...] = ()

    @property
    def key(self) -> str:
        return f"{self.lookup_name}:{self.value}"


@dataclass(frozen=True)
class DdVersion:
    version: str
    models: tuple[Model, ...]
    fields: tuple[Field, ...]
    lookups: tuple[LookupValue, ...]


def detect_layout(sheet_names: Iterable[str]) -> str:
    """The layout, from the tab names alone. A set of tabs that matches neither layout, or both, is
    refused rather than guessed."""
    names = set(sheet_names)
    legacy = names.issuperset(LEGACY_TABS)
    v2 = names.issuperset(V2_TABS)
    if legacy and v2:
        raise ValueError(f"tabs {sorted(names)} hold both layouts, so neither can be read")
    if legacy:
        return LEGACY
    if v2:
        return V2
    raise ValueError(
        f"tabs {sorted(names)} match no Data Dictionary layout: "
        f"expected {' and '.join(LEGACY_TABS)}, or {', '.join(V2_TABS)}"
    )


def version_key(value: object) -> tuple[int, ...]:
    """A version as numbers, for comparing. Blank is (); anything that is not a version is refused."""
    text = _text(value)
    if not text:
        return ()
    if not _VERSION.fullmatch(text):
        raise ValueError(f"{value!r} is not a version")
    parts = [int(part) for part in text.split(".")]
    while len(parts) > 1 and parts[-1] == 0:
        parts.pop()
    return tuple(parts)


def read_sheet(path: str, version: str) -> DdVersion:
    """Read either layout into one DdVersion.

    A v2 sheet is cumulative, so only rows whose AddedInVersion is blank or not later than
    `version` belong to that version.
    """
    workbook = load_workbook(path, read_only=True, data_only=True)
    try:
        if detect_layout(workbook.sheetnames) == LEGACY:
            return _legacy_version(version, *(_sheet_rows(workbook[tab]) for tab in LEGACY_TABS))
        return _v2_version(version, {tab: _sheet_rows(workbook[tab]) for tab in V2_TABS})
    finally:
        workbook.close()


def read_json(path: str, version: str) -> DdVersion:
    """Read either generated JSON shape into one DdVersion.

    The shape is detected from the top-level keys. As with a v2 sheet, v2 JSON is cumulative, so
    only rows whose AddedInVersion is blank or not later than `version` belong to that version.
    """
    content = json.loads(Path(path).read_text(encoding="utf-8"))
    if not isinstance(content, dict):
        raise ValueError(f"{path}: not a Data Dictionary JSON object")
    if "fields" in content and "lookups" in content:
        return _legacy_json_version(content, version, path)
    if detect_layout(content) == V2:
        return _v2_version(version, {tab: _json_rows(content, tab) for tab in V2_TABS})
    raise ValueError(f"{path}: legacy JSON has fields and lookups arrays; v2 JSON has {', '.join(V2_TABS)}")


# --- cells -------------------------------------------------------------------------------------------


# A numeric character reference, such as &#xc5; for Å. DD 1.7 wrote some characters this way; the
# files are UTF-8, so the character itself is what was meant. A no-break space (&#xa0;) is read as a
# space: DD 1.7 wrote "N.&#xa0;Dak." where DD 2.0 writes "N. Dak.", and no standard name differs by it.
_CHARACTER_REFERENCE = re.compile(r"&#(?:[xX]([0-9a-fA-F]+)|([0-9]+));")


def _character(match: re.Match) -> str:
    hexadecimal, decimal = match.groups()
    return chr(int(hexadecimal, 16) if hexadecimal else int(decimal))


def _text(value: object) -> str:
    """A cell or JSON value as text, as the generator writes it, trimmed, with any numeric character
    reference read as the character it stands for and a no-break space as a space."""
    if value is None:
        return ""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, float) and value.is_integer():
        return str(int(value))
    return _CHARACTER_REFERENCE.sub(_character, str(value)).replace("\xa0", " ").strip()


def _flag(value: object, where: str) -> bool | None:
    """A yes-or-no cell: True, False, or None when blank. Anything else is refused."""
    if isinstance(value, bool):
        return value
    text = _text(value).lower()
    if not text:
        return None
    if text in _TRUE:
        return True
    if text in _FALSE:
        return False
    raise ValueError(f"{where}: {value!r} is not TRUE or FALSE")


def _names(value: object) -> tuple[str, ...]:
    """A comma-separated list of names, or a JSON array of them, trimmed, in the order written."""
    parts = [_text(part) for part in value] if isinstance(value, (list, tuple)) else _text(value).split(",")
    return tuple(name for name in (part.strip() for part in parts) if name)


def _cell(row: Mapping[str, object], *columns: str) -> object:
    """The value of the first of `columns` that the row fills: a column renamed between layouts."""
    return next((row[column] for column in columns if _text(row.get(column))), None)


def _has_values(row: Mapping[str, object]) -> bool:
    return any(_text(value) for value in row.values())


# --- rows to elements ----------------------------------------------------------------------------------


def _model_row(row: Mapping[str, object], where: str) -> Model | None:
    name = _text(row.get("ModelName"))
    if not name:
        if _has_values(row):
            raise ValueError(f"{where}: a row with values and no ModelName")
        return None
    return Model(
        name=name,
        model_type=_text(row.get("ModelType")),
        added_in=_text(row.get("AddedInVersion")),
        status=_text(row.get("ElementStatus")),
        definition=_text(row.get("Definition")),
        synonyms=_names(row.get("Synonyms")),
        key_fields=_text(row.get("PrimaryKeyFieldKeys")),
        timestamp_field=_text(row.get("ModificationTimestampFieldKey")),
    )


def _field_row(row: Mapping[str, object], where: str) -> Field | None:
    model = _text(_cell(row, "ModelName", "ResourceName"))
    name = _text(row.get("StandardName"))
    if not model and not name:
        if _has_values(row):
            raise ValueError(f"{where}: a row with values and no model or StandardName")
        return None
    if not model or not name:
        raise ValueError(f"{where}: a field row needs both a model and a StandardName")
    simple_type = _text(row.get("SimpleDataType"))
    return Field(
        model=model,
        name=name,
        simple_type=simple_type,
        lookup_name=_text(row.get("LookupName")),
        lookup_status=_text(row.get("LookupStatus")),
        collection=_flag(row.get("CollectionYN"), where) is True or simple_type in MULTI_VALUE_TYPES,
        source_model=_text(_cell(row, "SourceModelName", "SourceResource")),
        display_name=_text(row.get("DisplayName")),
        definition=_text(row.get("Definition")),
        status=_text(row.get("ElementStatus")),
        added_in=_text(row.get("AddedInVersion")),
        synonyms=_names(row.get("Synonyms")),
        nullable=_flag(row.get("NullableYN"), where) is not False,
        expandable=_flag(row.get("ExpandableYN"), where),
    )


def _lookup_row(row: Mapping[str, object], where: str) -> LookupValue | None:
    lookup = _text(row.get("LookupName"))
    # LookupDisplayName is the older name of StandardLookupValue; the generator reads it the same way.
    value = _text(_cell(row, "StandardLookupValue", "LookupDisplayName"))
    if not lookup and not value:
        if _has_values(row):
            raise ValueError(f"{where}: a row with values and no LookupName or StandardLookupValue")
        return None
    if not lookup or not value:
        raise ValueError(f"{where}: a lookup row needs both a LookupName and a StandardLookupValue")
    return LookupValue(
        lookup_name=lookup,
        value=value,
        legacy_odata_value=_text(row.get("LegacyODataValue")),
        definition=_text(row.get("Definition")),
        status=_text(row.get("ElementStatus")),
        added_in=_text(row.get("AddedInVersion")),
        synonyms=_names(row.get("Synonyms")),
    )


Rows = list[tuple[str, dict[str, object]]]


def _sheet_rows(ws) -> Rows:
    """(where, {column: value}) for each row that holds a value, from a worksheet whose first row
    names the columns. A column with no name is skipped; two columns with one name are refused."""
    # A read-only worksheet stops at the size its file states. The size is not always right, so read
    # every row the file holds.
    ws.reset_dimensions()
    rows = ws.iter_rows(values_only=True)
    columns = [_text(cell) for cell in next(rows, None) or ()]
    named = [column for column in columns if column]
    if len(named) != len(set(named)):
        raise ValueError(f"{ws.title}: two columns share a name")
    found: Rows = []
    for number, cells in enumerate(rows, start=2):
        row = {column: cell for column, cell in zip(columns, cells) if column and cell is not None}
        if row:
            found.append((f"{ws.title} row {number}", row))
    return found


def _json_rows(content: Mapping[str, object], tab: str) -> Rows:
    rows = content[tab]
    if not isinstance(rows, list) or not all(isinstance(row, dict) for row in rows):
        raise ValueError(f"{tab}: expected an array of row objects")
    found: Rows = []
    for index, row in enumerate(rows):
        named = {_text(key): value for key, value in row.items()}
        if len(named) != len(row):
            raise ValueError(f"{tab}[{index}]: two properties share a name")
        found.append((f"{tab}[{index}]", named))
    return found


def _parse(rows: Rows, parse: Callable[[Mapping[str, object], str], object]) -> list[tuple[str, object]]:
    return [(where, element) for where, row in rows if (element := parse(row, where)) is not None]


def _unique(elements: list[tuple[str, object]], what: str) -> tuple:
    """The elements, refusing two with one key."""
    seen: dict[str, str] = {}
    for where, element in elements:
        if element.key in seen:
            raise ValueError(f"two {what} rows for {element.key}: {seen[element.key]} and {where}")
        seen[element.key] = where
    return tuple(element for _, element in elements)


def _in_version(elements: list[tuple[str, object]], target: tuple[int, ...]) -> list[tuple[str, object]]:
    kept = []
    for where, element in elements:
        try:
            added = version_key(element.added_in)
        except ValueError as error:
            raise ValueError(f"{where}: AddedInVersion {element.added_in!r} is not a version") from error
        if added <= target:
            kept.append((where, element))
    return kept


# --- versions ----------------------------------------------------------------------------------------------


def _legacy_version(version: str, field_rows: Rows, lookup_rows: Rows) -> DdVersion:
    fields = _unique(_parse(field_rows, _field_row), "Fields")
    lookups = _unique(_parse(lookup_rows, _lookup_row), "Lookups")
    # The legacy layout has no NullableYN column, so whether a field may be null is unknown.
    fields = tuple(replace(field, nullable=None) for field in fields)
    # The legacy layout has no Model tab: its models are the resources its fields name, and what a
    # Model tab would add is unknown rather than empty.
    models = tuple(Model(name, synonyms=None) for name in sorted({field.model for field in fields}))
    return DdVersion(version, models, fields, lookups)


def _v2_version(version: str, tabs: Mapping[str, Rows]) -> DdVersion:
    target = version_key(version)
    if not target:
        raise ValueError("a version to read is required")
    return DdVersion(
        version,
        _unique(_in_version(_parse(tabs["Model"], _model_row), target), "Model"),
        _unique(_in_version(_parse(tabs["Field"], _field_row), target), "Field"),
        _unique(_in_version(_parse(tabs["Lookup"], _lookup_row), target), "Lookup"),
    )


def _legacy_json_version(content: Mapping[str, object], version: str, path: str) -> DdVersion:
    stated = content.get("version")
    if _text(stated) and version_key(stated) != version_key(version):
        raise ValueError(f"{path} holds DD {stated}, not DD {version}")
    fields = _unique([(f"fields[{i}]", _json_field(f, f"fields[{i}]")) for i, f in enumerate(content["fields"])],
                     "fields")
    lookups = _unique([(f"lookups[{i}]", _json_lookup(v, f"lookups[{i}]")) for i, v in enumerate(content["lookups"])],
                      "lookups")
    return DdVersion(version, _json_models(content, path), fields, lookups)


def _json_models(content: Mapping[str, object], path: str) -> tuple[Model, ...]:
    """The models from `models` where the JSON has it, checked against `resources`, which lists the
    same names, as strings in the generated JSON or as {"resourceName": ...} objects."""
    named = None
    if "resources" in content:
        named = sorted({_resource_name(r, f"resources[{i}]") for i, r in enumerate(content["resources"])})
    if "models" not in content:
        if named is None:
            raise ValueError(f"{path}: neither models nor resources")
        return tuple(Model(name, synonyms=None) for name in named)
    models = []
    for index, entry in enumerate(content["models"]):
        name = _text(entry.get("modelName")) if isinstance(entry, dict) else ""
        if not name:
            raise ValueError(f"{path} models[{index}]: no modelName")
        model_type = _text(entry.get("modelType"))
        models.append((f"models[{index}]",
                       Model(name, _MODEL_TYPES_FROM_JSON.get(model_type, model_type), synonyms=None)))
    found = _unique(models, "models")
    if named is not None and sorted(model.name for model in found) != named:
        raise ValueError(f"{path}: models and resources name different resources")
    return found


def _resource_name(entry: object, where: str) -> str:
    name = _text(entry.get("resourceName")) if isinstance(entry, dict) else _text(entry)
    if not name or not isinstance(entry, (dict, str)):
        raise ValueError(f"{where}: not a resource name")
    return name


def _annotations(element: Mapping[str, object], where: str) -> dict[str, str]:
    found: dict[str, str] = {}
    for annotation in element.get("annotations") or ():
        term = _text(annotation.get("term"))
        if term in found:
            raise ValueError(f"{where}: two {term} annotations")
        found[term] = _text(annotation.get("value"))
    return found


def _json_field(field: object, where: str) -> Field:
    if not isinstance(field, dict):
        raise ValueError(f"{where}: not a field object")
    model, name = _text(field.get("resourceName")), _text(field.get("fieldName"))
    if not model or not name:
        raise ValueError(f"{where}: a field needs a resourceName and a fieldName")
    annotations = _annotations(field, where)
    odata_type = _text(field.get("type"))
    collection = field.get("isCollection") is True
    return Field(
        model=model,
        name=name,
        simple_type=_json_simple_type(field, odata_type, collection, name),
        lookup_name=odata_type[len(ENUM_TYPE_PREFIX):] if odata_type.startswith(ENUM_TYPE_PREFIX) else "",
        lookup_status=_text(field.get("lookupStatus")),
        collection=collection,
        source_model=_text(field.get("sourceResource")),
        display_name=annotations.get(STANDARD_NAME, ""),
        definition=annotations.get(DESCRIPTION, ""),
        status=_text(field.get("elementStatus")),
        synonyms=_names(field.get("synonyms")),
        # The generator writes true where its sheet said nothing; only false is a statement.
        nullable=False if field.get("nullable") is False else None,
    )


def _json_simple_type(field: Mapping[str, object], odata_type: str, collection: bool, name: str) -> str:
    """The SimpleDataType the generator turned into this field's OData type."""
    if field.get("isExpansion") is True:
        return "Collection" if collection else "Resource"
    if odata_type.startswith(ENUM_TYPE_PREFIX) or (field.get("isEnumeration") is True and collection):
        return "String List, Multi" if collection else "String List, Single"
    if odata_type == "Edm.Int64":
        return "Number" if name in _INT64_NUMBER_FIELDS else "Integer"
    return _SIMPLE_TYPE_FROM_EDM.get(odata_type, odata_type)


def _json_lookup(lookup: object, where: str) -> LookupValue:
    if not isinstance(lookup, dict):
        raise ValueError(f"{where}: not a lookup object")
    name = _text(lookup.get("lookupName"))
    if not name.startswith(ENUM_TYPE_PREFIX) or name == ENUM_TYPE_PREFIX:
        raise ValueError(f"{where}: lookupName {name!r} does not start with {ENUM_TYPE_PREFIX}")
    annotations = _annotations(lookup, where)
    value = annotations.get(STANDARD_NAME, "")
    if not value:
        raise ValueError(f"{where}: no {STANDARD_NAME} annotation")
    return LookupValue(
        lookup_name=name[len(ENUM_TYPE_PREFIX):],
        value=value,
        legacy_odata_value=annotations.get(LEGACY_ODATA_VALUE, ""),
        definition=annotations.get(DESCRIPTION, ""),
        synonyms=_names(annotations.get(SYNONYMS)),
    )
