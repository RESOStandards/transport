"""
Classify every change between two Data Dictionary versions, and check the outputs of a version
evolution against the RESO versioning rules (versioning.md at the repository root).

The break test: a change is breaking when the standard location or type of an element changes, so a
consumer has to change where or how it reads the element, even when the values are unchanged. A
field moving to another model, a value moving to another lookup, a field's type or lookup changing
and a name changing its spelling are all breaking. An addition, a soft deprecation and an editorial
change are not.

The set attached to a field is part of its type. Open, Open with Enumerations and Locked with
Enumerations are different kinds of set, so any change of LookupStatus is a type change, in either
direction: opening a locked lookup means a consumer that supported a fixed list must now support
anything, and closing one means a provider's own values stop being valid. The reasoning for each
direction is in dd-lookup-status-changes.md.

Names are compared the way RESO compares a provider's values with the Data Dictionary's: ignoring
case, spaces and punctuation. A removed name and an added name that compare equal that way, in the
same model or the same lookup, are one element whose spelling changed. That is one `recase` change,
MAJOR, never a deprecation and an addition: the Data Dictionary's names are exact identifiers, so the
current spelling stops being one. A new spelling is a replacement, and coexists the way every
replacement does. A provider may keep a replaced model, field or value beside the new one, except
where the Data Dictionary lists the replaced name as a disallowed synonym of the new element, which
cannot coexist with it, and except where a single-value field uses the lookup: such a field holds
one value, so the replaced value goes in a separate local field beside the standard one.

Adding a standard value is an addition, even where a provider already sends a local value with the
same meaning: standardizing it adds a new element, with a testing rule for that element, and changes
no rule on an existing one. A disallowed synonym is not standardization. Adding one forbids a local
name, so a provider that uses it has to change its API with no period of coexistence; removing one
changes the testing rules on an existing element, since a name that failed now passes. Both are
MAJOR. They follow the two LookupStatus directions: toward closed breaks providers, toward open
breaks consumers. A lookup value's synonyms are allowed alternate names, and no rule yet covers a
change to them. Nor are a model's synonyms disallowed: certification flags a model a provider names
by one, and the provider maps it to the standard model, so adding or removing one is MINOR. A
disallowed synonym for a resource, which versioning.md makes MAJOR, has no column in either layout.

What is compared:

  Models   the name, ModelType, Synonyms and ElementStatus; the Definition, PrimaryKeyFieldKeys and
           ModificationTimestampFieldKey once both versions state them
  Fields   the name, SimpleDataType, CollectionYN, SourceModelName, LookupStatus, LookupName,
           DisplayName, Definition, Synonyms and ElementStatus; NullableYN and ExpandableYN once
           both versions state them, which the legacy layout does not; the element it is replaced by
  Values   the name, LegacyODataValue, Definition, Synonyms and ElementStatus; the element it is
           replaced by

AddedInVersion, the identifiers, the translations, the suggested lengths and the other columns that
do not change the standard are not compared. Nor are PropertyTypes, which versioning.md makes MINOR:
the generated JSON does not carry them, so a version that changes only PropertyTypes reads as PATCH
here.

Every difference comes out as a change. A difference that no rule covers is `unclassified`, and an
element that left one model or lookup while one of the same name appeared in another, with nothing
linking them, is a `move-candidate`. Whether either breaks anything is not known, so both are
FLAGGED: neither raises the release level nor counts against a minor version, `flagged` lists them
for a person to rule on, and none is dropped.

A lookup that is gone, while the fields that named it now name other lookups, was merged, split or
renamed: one `lookup-merge`, `lookup-split` or `lookup-rename` on the lookup, besides the change on
each field. The fields are the link. The lookup's values are carried into the lookups that took its
fields, never paired with every lookup that gained a value of the same name. The new set should be
the union of the old ones, so a value two old lookups share is one value. A value carried under a new
spelling is a `recase`, checked against the naming conventions and then by a person; a value missing
from the union is a removal a person reviews; and where the values carried into one new value had
different definitions, those definitions have to be merged too, a `definition-merge` for a person.

Each change carries `level`, the bump RESO gives it, and `spec_level`, the level versioning.md
states where it states one, otherwise the same as `level`. They differ for LookupName, which
versioning.md lists as a PATCH column while pointing a field at another set of values breaks it.

Coexistence, what a provider may do while an element changes:

  none-needed     an addition, an editorial change, a removed synonym, a value removed from an open
                  lookup, a model removed
  local-field     a field removed; a value removed from a locked lookup; a lookup closed to Locked
                  with Enumerations; a single-value field's lookup opened; a value replaced,
                  respelled or moved out of a lookup that a single-value field uses
  parallel        a multi-value field's lookup opened; a model or field replaced, moved or
                  respelled; a value replaced, respelled or moved out of a lookup that only
                  multi-value fields use; a model synonym added
  cannot-coexist  a type change; a field pointed at another lookup; a lookup respelled, merged, split
                  or renamed; a disallowed synonym added; an Open lookup given standard values; a
                  replacement or respelling whose replaced name is a disallowed synonym of the new
                  element; anything flagged

Known answers: DD 1.7 to 2.0 is a major version; Property.CurrentUse and Property.PossibleUse moved
to the combined CurrentOrPossibleUse lookup, one lookup-merge whose 43 values are the union of the two
old sets. DD 2.0 to 2.1 is a minor version whose only breaking changes are two LookupStatus changes,
Open to Open with Enumerations on Property.StreetSuffix and OUID.OrganizationSocialMediaType. A
comparison that leaves LookupStatus out finds none.

Usage (library only):

    from dd_evolution import classify, release_level, minor_violations, flagged
    changes = classify(old, new)
"""

from __future__ import annotations

import re
from collections import defaultdict
from collections.abc import Iterable, Mapping
from dataclasses import dataclass, replace

from dd_model import DdVersion, Field, LookupValue, Model, version_key

# Levels, in order of severity.
PATCH = "PATCH"
MINOR = "MINOR"
MAJOR = "MAJOR"
LEVELS = (PATCH, MINOR, MAJOR)
# A change no rule decides. It is not known to break anything, so it waits for a person to rule
# rather than raising the release level.
FLAGGED = "FLAGGED"

# Change kinds.
ADD = "add"
SOFT_DEPRECATE = "soft-deprecate"
RECASE = "recase"
REPLACE = "replace"
MOVE = "move"
VALUE_MOVE = "value-move"
TYPE_CHANGE = "type-change"
LOOKUP_CHANGE = "lookup-change"
REMOVE_FROM_CLOSED = "remove-from-closed-lookup"
DEFINITION_CHANGE = "definition-change"
DISPLAY_CHANGE = "display-change"
SYNONYM_ADDED = "synonym-added"
SYNONYM_REMOVED = "synonym-removed"
MOVE_CANDIDATE = "move-candidate"
LOOKUP_MERGE = "lookup-merge"
LOOKUP_SPLIT = "lookup-split"
LOOKUP_RENAME = "lookup-rename"
DEFINITION_MERGE = "definition-merge"
UNCLASSIFIED = "unclassified"

# Coexistence: what a provider may do while an element changes.
NONE_NEEDED = "none-needed"
PARALLEL = "parallel"
CANNOT_COEXIST = "cannot-coexist"
# The provider carries the value in a separate local field, mapped to the standard where it can be.
LOCAL_FIELD = "local-field"

# The kinds of set a field's LookupStatus names, from least to most closed.
OPEN = "Open"
OPEN_WITH_ENUMERATIONS = "Open with Enumerations"
LOCKED_WITH_ENUMERATIONS = "Locked with Enumerations"
LOOKUP_STATUSES = (OPEN, OPEN_WITH_ENUMERATIONS, LOCKED_WITH_ENUMERATIONS)

DEPRECATED = "Deprecated"
# ElementStatus values, compared without case, that keep an element in the standard. Moving between
# them changes neither where an element is nor its type.
CURRENT_STATUSES = frozenset({"", "active", "approved", "proposed", "draft"})

# The attribute each kind of element is named by.
MODEL_NAME = "ModelName"
STANDARD_NAME = "StandardName"
STANDARD_LOOKUP_VALUE = "StandardLookupValue"
LOOKUP_NAME = "LookupName"

# A Resource and a Collection are one expansion, single or multiple; the v2 layout may also write a
# multiple one as a Resource with CollectionYN set.
EXPANSION_TYPES = frozenset({"Resource", "Collection"})
# The multiplicity a SimpleDataType implies where CollectionYN does not say otherwise.
_TYPE_MULTIPLICITY = {"String List, Single": False, "String List, Multi": True, "Collection": True, "Resource": False}


@dataclass(frozen=True)
class Change:
    kind: str
    element: str
    attribute: str
    old: str
    new: str
    breaking: bool
    level: str
    spec_level: str
    coexistence: str
    needs_review: bool = False


# --- classify ----------------------------------------------------------------------------------------


def classify(old: DdVersion, new: DdVersion) -> tuple[Change, ...]:
    """Every difference between two versions, each with its kind, level and coexistence.

    Changes come out in a fixed order: models, lookups, fields, then values, each by element. Two
    entries for one element are one entry when they are equal and refused when they are not.
    """
    old_models, new_models = _index(old.models, "model"), _index(new.models, "model")
    old_fields, new_fields = _index(old.fields, "field"), _index(new.fields, "field")
    old_values, new_values = _index(old.lookups, "lookup value"), _index(new.lookups, "lookup value")
    changes: list[Change] = []

    # Models and lookups whose names changed spelling come first, and the older version is renamed to
    # match, so each respelling is one change on the element respelled and not one on every field,
    # value and reference that names it.
    model_names, unclear_models = _respell_models(old_models, new_models, changes)
    lookup_names = _respell_lookups(old_fields, old_values, new_fields, new_values, changes)
    old_fields = _index((_renamed_field(f, model_names, lookup_names) for f in old_fields.values()), "field")
    old_values = _index((_renamed_value(v, model_names, lookup_names) for v in old_values.values()), "lookup value")

    _compare_models(old_models, new_models, model_names, unclear_models, changes)
    field_pairs = _pair(old_fields, new_fields, _field_container, STANDARD_NAME, changes)
    value_pairs = _pair(old_values, new_values, _value_container, STANDARD_LOOKUP_VALUE, changes)

    fields_by_lookup: dict[str, list[Field]] = defaultdict(list)
    for field in new_fields.values():
        if field.lookup_name:
            fields_by_lookup[field.lookup_name].append(field)

    # A lookup that is gone, whose fields now name other lookups, was merged, split or renamed. Its
    # values are accounted for in the lookups that took its fields, not paired with every lookup that
    # gained a value of the same name.
    successors = _lookup_successors(field_pairs.matched, new_fields, _lookup_names(new_fields, new_values))
    changes.extend(_succession_changes(successors))

    for new_key, old_field in field_pairs.matched.items():
        new_field = new_fields[new_key]
        if old_field.key != new_key:
            changes.append(_field_respelling(old_field, new_field))
        changes.extend(_field_changes(old_field, new_field))
    for new_key, old_value in value_pairs.matched.items():
        new_value = new_values[new_key]
        lookup_fields = fields_by_lookup.get(new_value.lookup_name, [])
        if old_value.key != new_key:
            changes.append(_value_respelling(old_value, new_value, lookup_fields))
        changes.extend(_value_changes(old_value, new_value, lookup_fields))

    # Replacement links, then elements that left one container and appeared in another, then what is
    # left: the additions and the removals.
    taken: set[str] = set()
    _links(new_fields, field_pairs.matched, new_fields, new_values, fields_by_lookup, field_pairs.added, value_pairs.added,
           taken, changes)
    _links(new_values, value_pairs.matched, new_fields, new_values, fields_by_lookup, field_pairs.added,
           value_pairs.added, taken, changes)
    field_added = [k for k in field_pairs.added if k not in taken]
    value_added = [k for k in value_pairs.added if k not in taken]
    carried_old, carried_new = _carry_values(successors, old_values, value_pairs.removed, new_values, value_added,
                                             fields_by_lookup, changes)
    value_removed = [k for k in value_pairs.removed if k not in carried_old]
    value_added = [k for k in value_added if k not in carried_new]
    field_removed, field_added = _move_candidates(old_fields, field_pairs.removed, new_fields, field_added,
                                                  _field_container, changes)
    value_removed, value_added = _move_candidates(old_values, value_removed, new_values, value_added,
                                                  _value_container, changes)

    locked = {f.lookup_name for f in (*old_fields.values(), *new_fields.values())
              if f.lookup_status == LOCKED_WITH_ENUMERATIONS}
    changes.extend(_added(key, STANDARD_NAME, new_fields[key].name) for key in field_added)
    changes.extend(_added(key, STANDARD_LOOKUP_VALUE, new_values[key].value) for key in value_added)
    changes.extend(_removed(key, STANDARD_NAME, old_fields[key].name, LOCAL_FIELD) for key in field_removed)
    for key in value_removed:
        value = old_values[key]
        if value.lookup_name in locked:
            changes.append(Change(REMOVE_FROM_CLOSED, key, STANDARD_LOOKUP_VALUE, value.value, "", True, MAJOR, MAJOR,
                                  LOCAL_FIELD))
        else:
            changes.append(_removed(key, STANDARD_LOOKUP_VALUE, value.value, NONE_NEEDED))

    return tuple(sorted(dict.fromkeys(changes), key=_order))


def _index(elements: Iterable, what: str) -> dict:
    """{key: element}. An element listed twice is kept once; two different elements under one key
    are refused rather than one of them picked."""
    found: dict = {}
    for element in elements:
        seen = found.setdefault(element.key, element)
        if seen != element:
            raise ValueError(f"two different {what} entries for {element.key}")
    return found


def _normal(name: str) -> str:
    """A name as RESO compares names: without case, spaces or punctuation."""
    return "".join(ch for ch in name.casefold() if ch.isalnum()) or name


def _respellings(removed: Iterable[tuple[str, str]], added: Iterable[tuple[str, str]]):
    """Pair each removed (container, name) with the added one in the same container whose name
    compares equal. Returns {(container, old name): new name} where exactly one name on each side
    compares equal, and every (container, old name, new name) where more than one does."""
    groups: dict[tuple[str, str], tuple[list[str], list[str]]] = defaultdict(lambda: ([], []))
    for container, name in removed:
        groups[(container, _normal(name))][0].append(name)
    for container, name in added:
        groups[(container, _normal(name))][1].append(name)
    pairs: dict[tuple[str, str], str] = {}
    unclear: list[tuple[str, str, str]] = []
    for (container, _), (old_names, new_names) in sorted(groups.items()):
        if len(old_names) == 1 and len(new_names) == 1:
            pairs[(container, old_names[0])] = new_names[0]
        elif old_names and new_names:
            unclear.extend((container, o, n) for o in sorted(old_names) for n in sorted(new_names))
    return pairs, unclear


def _respell_models(old_models: Mapping[str, Model], new_models: Mapping[str, Model], changes: list[Change]):
    """{old name: new name} for each model respelled, and the names that respell ambiguously."""
    pairs, unclear = _respellings([("", name) for name in old_models.keys() - new_models.keys()],
                                  [("", name) for name in new_models.keys() - old_models.keys()])
    names = {old_name: new_name for (_, old_name), new_name in pairs.items()}
    for old_name, new_name in names.items():
        changes.append(Change(RECASE, new_name, MODEL_NAME, old_name, new_name, True, MAJOR, MAJOR,
                              _beside(old_name, new_models[new_name].synonyms or ())))
    changes.extend(_unclassified(new_name, MODEL_NAME, old_name, new_name) for _, old_name, new_name in unclear)
    return names, {name for _, old_name, new_name in unclear for name in (old_name, new_name)}


def _lookup_names(fields: Mapping[str, Field], values: Mapping[str, LookupValue]) -> set[str]:
    """The lookups a version has: those with values and those a field names."""
    return {v.lookup_name for v in values.values()} | {f.lookup_name for f in fields.values() if f.lookup_name}


def _respell_lookups(old_fields, old_values, new_fields, new_values, changes: list[Change]):
    old_names, new_names = _lookup_names(old_fields, old_values), _lookup_names(new_fields, new_values)
    pairs, unclear = _respellings([("", n) for n in old_names - new_names], [("", n) for n in new_names - old_names])
    names = {old_name: new_name for (_, old_name), new_name in pairs.items()}
    # A field names one lookup, so it cannot name both spellings.
    changes.extend(Change(RECASE, new_name, LOOKUP_NAME, old_name, new_name, True, MAJOR, PATCH, CANNOT_COEXIST)
                   for old_name, new_name in names.items())
    changes.extend(_unclassified(new_name, LOOKUP_NAME, old_name, new_name) for _, old_name, new_name in unclear)
    return names


def _renamed_key(key: str, models: Mapping[str, str], lookups: Mapping[str, str]) -> str:
    if not key:
        return key
    if ":" in key:
        lookup, value = key.split(":", 1)
        return f"{lookups.get(lookup, lookup)}:{value}"
    if "." in key:
        model, name = key.split(".", 1)
        return f"{models.get(model, model)}.{name}"
    return models.get(key, key)


def _renamed_field(field: Field, models: Mapping[str, str], lookups: Mapping[str, str]) -> Field:
    return replace(field, model=models.get(field.model, field.model),
                   source_model=models.get(field.source_model, field.source_model),
                   lookup_name=lookups.get(field.lookup_name, field.lookup_name),
                   replaced_by=_renamed_key(field.replaced_by, models, lookups))


def _renamed_value(value: LookupValue, models: Mapping[str, str], lookups: Mapping[str, str]) -> LookupValue:
    return replace(value, lookup_name=lookups.get(value.lookup_name, value.lookup_name),
                   replaced_by=_renamed_key(value.replaced_by, models, lookups))


def _compare_models(old_models, new_models, renamed: Mapping[str, str], unclear: set[str],
                    changes: list[Change]) -> None:
    for name in sorted(old_models.keys() & new_models.keys()):
        changes.extend(_model_changes(old_models[name], new_models[name]))
    for old_name, new_name in renamed.items():
        changes.extend(_model_changes(old_models[old_name], new_models[new_name]))
    for name in sorted(old_models.keys() - new_models.keys() - set(renamed) - unclear):
        changes.append(_removed(name, MODEL_NAME, name, NONE_NEEDED))
    for name in sorted(new_models.keys() - old_models.keys() - set(renamed.values()) - unclear):
        changes.append(_added(name, MODEL_NAME, name))


def _field_container(field: Field) -> tuple[str, str]:
    return field.model, field.name


def _value_container(value: LookupValue) -> tuple[str, str]:
    return value.lookup_name, value.value


@dataclass(frozen=True)
class _Pairs:
    matched: dict  # new key: old element, for the same element in both versions
    removed: list  # old keys with no counterpart
    added: list  # new keys with no counterpart


def _pair(old: Mapping, new: Mapping, container, attribute: str, changes: list[Change]) -> _Pairs:
    """Match the elements of two versions: by key, then by a respelled name in the same container.
    Names that respell ambiguously are reported, unclassified, and matched to nothing."""
    removed, added = sorted(old.keys() - new.keys()), sorted(new.keys() - old.keys())
    pairs, unclear = _respellings([container(old[k]) for k in removed], [container(new[k]) for k in added])
    separator = ":" if attribute == STANDARD_LOOKUP_VALUE else "."
    matched = {key: old[key] for key in sorted(old.keys() & new.keys())}
    matched.update({f"{c}{separator}{n}": old[f"{c}{separator}{o}"] for (c, o), n in pairs.items()})
    changes.extend(_unclassified(f"{c}{separator}{n}", attribute, o, n) for c, o, n in unclear)
    gone = {f"{c}{separator}{o}" for c, o, _ in unclear} | {f"{c}{separator}{o}" for c, o in pairs}
    came = {f"{c}{separator}{n}" for c, _, n in unclear} | set(matched)
    return _Pairs(matched, [k for k in removed if k not in gone], [k for k in added if k not in came])


# --- one element in both versions ----------------------------------------------------------------------


def _beside(replaced_name: str, synonyms: Iterable[str]) -> str:
    """A replaced model or field may stay beside the new one, unless its name is a disallowed synonym
    of the new one."""
    return CANNOT_COEXIST if replaced_name in synonyms else PARALLEL


def _field_respelling(old: Field, new: Field) -> Change:
    return Change(RECASE, new.key, STANDARD_NAME, old.name, new.name, True, MAJOR, MAJOR,
                  _beside(old.name, new.synonyms))


def _value_respelling(old: LookupValue, new: LookupValue, lookup_fields: list[Field]) -> Change:
    return Change(RECASE, new.key, STANDARD_LOOKUP_VALUE, old.value, new.value, True, MAJOR, MAJOR,
                  _value_coexistence(lookup_fields))


def _value_coexistence(lookup_fields: list[Field]) -> str:
    """A replaced value can be sent beside the new one only where every field using the lookup holds
    more than one value. A single-value field holds one, so the replaced value goes in a separate
    local field. A lookup no field uses gets the same answer."""
    return PARALLEL if lookup_fields and all(f.collection for f in lookup_fields) else LOCAL_FIELD


def _model_changes(old: Model, new: Model) -> list[Change]:
    key = new.key
    found: list[Change] = []
    if old.model_type != new.model_type:
        found.append(_type_change(key, "ModelType", old.model_type, new.model_type,
                                  review=not (old.model_type and new.model_type)))
    if old.definition and new.definition and old.definition != new.definition:
        found.append(_definition_change(key, old.definition, new.definition))
    # Model synonyms are not disallowed, so one the legacy layout could not state is MINOR either way.
    before, after = set(old.synonyms or ()), set(new.synonyms or ())
    found.extend(Change(SYNONYM_ADDED, key, "Synonyms", "", name, False, MINOR, MINOR, PARALLEL)
                 for name in sorted(after - before))
    found.extend(Change(SYNONYM_REMOVED, key, "Synonyms", name, "", False, MINOR, MINOR, NONE_NEEDED)
                 for name in sorted(before - after))
    found.extend(_status_changes(key, old.status, new.status))
    for attribute, before, after in (("PrimaryKeyFieldKeys", old.key_fields, new.key_fields),
                                     ("ModificationTimestampFieldKey", old.timestamp_field, new.timestamp_field)):
        if before and after and before != after:
            found.append(_unclassified(key, attribute, before, after))
    return found


def _field_changes(old: Field, new: Field) -> list[Change]:
    key = new.key
    found: list[Change] = []
    type_changed = _simple_type_changed(old, new)
    if type_changed:
        found.append(_type_change(key, "SimpleDataType", old.simple_type, new.simple_type,
                                  review=not (old.simple_type and new.simple_type)))
    if old.collection != new.collection and not (type_changed and _types_carry_multiplicity(old, new)):
        found.append(_type_change(key, "CollectionYN", _yes_no(old.collection), _yes_no(new.collection)))
    # Where the SimpleDataType changed, a reference that only one side has comes with the new type
    # (a String has no lookup), so it is reported only when both sides have one.
    if old.source_model != new.source_model and (not type_changed or (old.source_model and new.source_model)):
        found.append(_type_change(key, "SourceModelName", old.source_model, new.source_model,
                                  review=not (old.source_model and new.source_model)))
    if old.lookup_status != new.lookup_status and (not type_changed or (old.lookup_status and new.lookup_status)):
        found.append(_lookup_status_change(key, old.lookup_status, new.lookup_status, new.collection))
    if old.lookup_name != new.lookup_name and (not type_changed or (old.lookup_name and new.lookup_name)):
        found.append(Change(LOOKUP_CHANGE, key, LOOKUP_NAME, old.lookup_name, new.lookup_name, True, MAJOR, PATCH,
                            CANNOT_COEXIST, not (old.lookup_name and new.lookup_name)))
    if old.display_name != new.display_name:
        found.append(Change(DISPLAY_CHANGE, key, "DisplayName", old.display_name, new.display_name, False, PATCH,
                            PATCH, NONE_NEEDED))
    if old.definition != new.definition:
        found.append(_definition_change(key, old.definition, new.definition))
    found.extend(_synonym_changes(key, old.synonyms, new.synonyms))
    found.extend(_status_changes(key, old.status, new.status))
    if old.nullable is not None and new.nullable is not None and old.nullable != new.nullable:
        found.append(_unclassified(key, "NullableYN", _yes_no(old.nullable), _yes_no(new.nullable)))
    if old.expandable is not None and new.expandable is not None and old.expandable != new.expandable:
        found.append(_unclassified(key, "ExpandableYN", _yes_no(old.expandable), _yes_no(new.expandable)))
    return found


def _value_changes(old: LookupValue, new: LookupValue, lookup_fields: list[Field]) -> list[Change]:
    key = new.key
    found: list[Change] = []
    if old.legacy_odata_value or new.legacy_odata_value:
        # A blank LegacyODataValue means the OData name is the StandardLookupValue itself.
        before, after = old.legacy_odata_value or old.value, new.legacy_odata_value or new.value
        if before != after and _normal(before) == _normal(after):
            found.append(Change(RECASE, key, "LegacyODataValue", before, after, True, MAJOR, MAJOR,
                                _value_coexistence(lookup_fields)))
        elif before != after:
            found.append(_unclassified(key, "LegacyODataValue", before, after))
    if old.definition != new.definition:
        found.append(_definition_change(key, old.definition, new.definition))
    # A value's synonyms are allowed alternate names, not disallowed ones, and no rule covers them yet.
    found.extend(_unclassified(key, "Synonyms", name, "") for name in sorted(set(old.synonyms) - set(new.synonyms)))
    found.extend(_unclassified(key, "Synonyms", "", name) for name in sorted(set(new.synonyms) - set(old.synonyms)))
    found.extend(_status_changes(key, old.status, new.status))
    return found


def _simple_type_changed(old: Field, new: Field) -> bool:
    if old.simple_type == new.simple_type:
        return False
    # A Collection is a Resource that holds several: the same type, written two ways.
    return not (old.simple_type in EXPANSION_TYPES and new.simple_type in EXPANSION_TYPES
                and old.collection == new.collection)


def _types_carry_multiplicity(old: Field, new: Field) -> bool:
    """Whether the change of SimpleDataType already says the multiplicity changed, as String List,
    Single to String List, Multi does, so it is not reported a second time as CollectionYN."""
    return (_TYPE_MULTIPLICITY.get(old.simple_type) == old.collection
            and _TYPE_MULTIPLICITY.get(new.simple_type) == new.collection)


def _lookup_status_change(key: str, old: str, new: str, multi_value: bool) -> Change:
    if old not in LOOKUP_STATUSES or new not in LOOKUP_STATUSES:
        return _type_change(key, "LookupStatus", old, new, review=True)
    if LOOKUP_STATUSES.index(new) < LOOKUP_STATUSES.index(old):
        # Toward open: a provider's own values go alongside the standard ones where the field holds
        # several, and in a separate local field where it holds one.
        coexistence = PARALLEL if multi_value else LOCAL_FIELD
    elif new == LOCKED_WITH_ENUMERATIONS:
        # Closed: a value with no standard equivalent moves to a separate local field.
        coexistence = LOCAL_FIELD
    else:
        # Open to Open with Enumerations: a provider's own value that means what a new standard value
        # means has to become that value; the two cannot both be sent.
        coexistence = CANNOT_COEXIST
    return _type_change(key, "LookupStatus", old, new, coexistence)


def _synonym_changes(key: str, old: Iterable[str], new: Iterable[str]) -> list[Change]:
    before, after = set(old), set(new)
    return ([Change(SYNONYM_ADDED, key, "Synonyms", "", name, True, MAJOR, MAJOR, CANNOT_COEXIST)
             for name in sorted(after - before)]
            + [Change(SYNONYM_REMOVED, key, "Synonyms", name, "", True, MAJOR, MAJOR, NONE_NEEDED)
               for name in sorted(before - after)])


def _status_changes(key: str, old: str, new: str) -> list[Change]:
    before, after = old.casefold(), new.casefold()
    if before == after or (before in CURRENT_STATUSES and after in CURRENT_STATUSES):
        return []
    if after == DEPRECATED.casefold():
        return [Change(SOFT_DEPRECATE, key, "ElementStatus", old, new, False, MINOR, MINOR, NONE_NEEDED)]
    # Leaving Deprecated, and any status the rules do not name.
    return [_unclassified(key, "ElementStatus", old, new)]


# --- elements in one version only ------------------------------------------------------------------------


def _links(elements, matched, new_fields, new_values, fields_by_lookup, fields_added, values_added,
           taken: set[str], changes: list[Change]) -> None:
    """Replacement links set, changed or withdrawn between the versions. A link to an element added
    in the new version accounts for that element, so it is not also reported as an addition."""
    added = set(fields_added) | set(values_added)
    for key in sorted(elements):
        element = elements[key]
        before = getattr(matched.get(key), "replaced_by", "")
        after = element.replaced_by
        if before == after:
            continue
        attribute = STANDARD_LOOKUP_VALUE if isinstance(element, LookupValue) else STANDARD_NAME
        if not after or before:
            changes.append(_unclassified(key, "ReplacedBy", before, after))
            continue
        target = new_fields.get(after) or new_values.get(after)
        if target is None or after == key:
            changes.append(_unclassified(key, "ReplacedBy", before, after))
            continue
        if after in added:
            taken.add(after)
        changes.append(_replacement(element, target, fields_by_lookup, attribute))


def _replacement(element, target, fields_by_lookup, attribute: str) -> Change:
    if isinstance(element, Field) and isinstance(target, Field):
        kind = REPLACE if element.model == target.model else MOVE
        coexistence = _beside(element.name, target.synonyms)
    elif isinstance(element, LookupValue) and isinstance(target, LookupValue):
        kind = REPLACE if element.lookup_name == target.lookup_name else VALUE_MOVE
        # The replaced value stays in its own lookup, so that lookup's fields decide.
        coexistence = _value_coexistence(fields_by_lookup.get(element.lookup_name, []))
    else:
        # A field replaced by a value, or a value by a field: two elements, which can stand side by side.
        kind, coexistence = REPLACE, PARALLEL
    return Change(kind, element.key, attribute, element.key, target.key, True, MAJOR, MAJOR, coexistence)


def _move_candidates(old: Mapping, removed: list[str], new: Mapping, added: list[str], container,
                     changes: list[Change]) -> tuple[list[str], list[str]]:
    """A removed element and an added one with the same name in different containers, with no link
    between them. They may be one element that moved or two that share a name, so each pair goes to
    a person, flagged. Returns the removed and added keys no pair accounts for."""
    by_name: dict[str, list[str]] = defaultdict(list)
    for key in added:
        by_name[_normal(container(new[key])[1])].append(key)
    paired_removed: set[str] = set()
    paired_added: set[str] = set()
    for key in removed:
        home, name = container(old[key])
        for other in by_name.get(_normal(name), []):
            if container(new[other])[0] != home:
                attribute = STANDARD_LOOKUP_VALUE if isinstance(old[key], LookupValue) else STANDARD_NAME
                changes.append(Change(MOVE_CANDIDATE, key, attribute, key, other, False, FLAGGED, FLAGGED,
                                      CANNOT_COEXIST, True))
                paired_removed.add(key)
                paired_added.add(other)
    return [k for k in removed if k not in paired_removed], [k for k in added if k not in paired_added]


def _lookup_successors(matched: Mapping[str, Field], new_fields: Mapping[str, Field],
                       new_lookups: set[str]) -> dict[str, set[str]]:
    """{gone lookup: the lookups its fields name now}. The fields are the link: a field kept its name
    and now names another lookup, and its old lookup is no longer in the new version."""
    successors: dict[str, set[str]] = defaultdict(set)
    for new_key, old_field in matched.items():
        before, after = old_field.lookup_name, new_fields[new_key].lookup_name
        if before and after and before != after and before not in new_lookups:
            successors[before].add(after)
    return dict(successors)


def _succession_changes(successors: Mapping[str, set[str]]) -> list[Change]:
    """One change for each merge, split or rename of a lookup. A field names one lookup, so the old and
    new names cannot both be sent; versioning.md lists LookupName as a PATCH column."""
    predecessors: dict[str, set[str]] = defaultdict(set)
    for old_name, new_names in successors.items():
        for new_name in new_names:
            predecessors[new_name].add(old_name)
    found: list[Change] = []
    for new_name, old_names in sorted(predecessors.items()):
        if len(old_names) > 1:
            found.append(Change(LOOKUP_MERGE, new_name, LOOKUP_NAME, ", ".join(sorted(old_names)), new_name, True,
                                MAJOR, PATCH, CANNOT_COEXIST))
    for old_name, new_names in sorted(successors.items()):
        if len(new_names) > 1:
            found.append(Change(LOOKUP_SPLIT, old_name, LOOKUP_NAME, old_name, ", ".join(sorted(new_names)), True,
                                MAJOR, PATCH, CANNOT_COEXIST))
        elif len(predecessors[next(iter(new_names))]) == 1:
            new_name = next(iter(new_names))
            found.append(Change(LOOKUP_RENAME, new_name, LOOKUP_NAME, old_name, new_name, True, MAJOR, PATCH,
                                CANNOT_COEXIST))
    return found


def _carry_values(successors: Mapping[str, set[str]], old_values: Mapping[str, LookupValue], removed: list[str],
                  new_values: Mapping[str, LookupValue], added: list[str],
                  fields_by_lookup: Mapping[str, list[Field]], changes: list[Change]) -> tuple[set[str], set[str]]:
    """Account for the values of each merged, split or renamed lookup in the lookups that succeed it.

    The new lookup should hold the union of the old sets: a value two old lookups share is one value.
    A value carried under its own name is not a change. One that matches only once case, spaces and
    punctuation are ignored is a respelling, checked against the naming conventions and then by a
    person. One with no match in any successor was dropped from the union, which a person reviews.
    Where the values carried into one new value had different definitions, the definitions have to be
    merged too. Returns the old and new value keys accounted for.
    """
    added_set = set(added)
    by_lookup: dict[str, list[LookupValue]] = defaultdict(list)
    for value in new_values.values():
        by_lookup[value.lookup_name].append(value)
    carried_old: set[str] = set()
    carried_new: set[str] = set()
    sources: dict[str, list[LookupValue]] = defaultdict(list)
    for key in removed:
        value = old_values[key]
        if value.lookup_name not in successors:
            continue
        candidates = [v for lookup in sorted(successors[value.lookup_name]) for v in by_lookup.get(lookup, [])]
        exact = [v for v in candidates if v.value == value.value]
        close = [v for v in candidates if _normal(v.value) == _normal(value.value)]
        carried_old.add(key)
        if exact or len(close) == 1:
            for target in exact or close:
                sources[target.key].append(value)
                if target.key in added_set:
                    carried_new.add(target.key)
                lookup_fields = fields_by_lookup.get(target.lookup_name, [])
                if target.value != value.value:
                    changes.append(Change(RECASE, target.key, STANDARD_LOOKUP_VALUE, value.value, target.value, True,
                                          MAJOR, MAJOR, _value_coexistence(lookup_fields), True))
                changes.extend(c for c in _value_changes(replace(value, lookup_name=target.lookup_name), target,
                                                         lookup_fields) if c.kind != DEFINITION_CHANGE)
        elif close:
            changes.extend(_unclassified(key, STANDARD_LOOKUP_VALUE, value.value, v.key) for v in close)
        else:
            changes.append(Change(SOFT_DEPRECATE, key, STANDARD_LOOKUP_VALUE, value.value, "", False, MINOR, MINOR,
                                  NONE_NEEDED, True))
    for target_key, carried in sorted(sources.items()):
        changes.extend(_definitions_carried(new_values[target_key], carried))
    return carried_old, carried_new


def _definitions_carried(target: LookupValue, carried: list[LookupValue]) -> list[Change]:
    """Definitions from more than one old value that differ have to be merged into the new one's,
    which a person does; one old definition that differs from the new one is a definition change."""
    definitions = {v.definition for v in carried if v.definition}
    if len(definitions) > 1:
        old = " | ".join(f"{v.key}: {v.definition}" for v in sorted(carried, key=lambda v: v.key) if v.definition)
        return [Change(DEFINITION_MERGE, target.key, "Definition", old, target.definition, False, PATCH, PATCH,
                       NONE_NEEDED, True)]
    if definitions and target.definition not in definitions:
        return [_definition_change(target.key, next(iter(definitions)), target.definition)]
    return []


# --- change constructors --------------------------------------------------------------------------------


def _added(element: str, attribute: str, name: str) -> Change:
    return Change(ADD, element, attribute, "", name, False, MINOR, MINOR, NONE_NEEDED)


def _removed(element: str, attribute: str, name: str, coexistence: str) -> Change:
    return Change(SOFT_DEPRECATE, element, attribute, name, "", False, MINOR, MINOR, coexistence)


def _type_change(element: str, attribute: str, old: str, new: str, coexistence: str = CANNOT_COEXIST,
                 review: bool = False) -> Change:
    return Change(TYPE_CHANGE, element, attribute, old, new, True, MAJOR, MAJOR, coexistence, review)


def _definition_change(element: str, old: str, new: str) -> Change:
    # A PATCH unless the new wording changes what the element means, which a person judges.
    return Change(DEFINITION_CHANGE, element, "Definition", old, new, False, PATCH, PATCH, NONE_NEEDED, True)


def _unclassified(element: str, attribute: str, old: str, new: str) -> Change:
    return Change(UNCLASSIFIED, element, attribute, old, new, False, FLAGGED, FLAGGED, CANNOT_COEXIST, True)


def _yes_no(flag: bool) -> str:
    return "true" if flag else "false"


_ELEMENT_ORDER = {"model": 0, "lookup": 1, "field": 2, "value": 3}


def _element_kind(change: Change) -> str:
    """Whether a change's element is a model, a lookup, a field or a lookup value."""
    if ":" in change.element:
        return "value"
    if "." in change.element:
        return "field"
    return "lookup" if change.attribute == LOOKUP_NAME else "model"


def _order(change: Change) -> tuple:
    return (_ELEMENT_ORDER[_element_kind(change)], change.element, change.attribute, change.kind, change.old,
            change.new)


# --- one version ---------------------------------------------------------------------------------------------


def lookup_status_problems(version: DdVersion) -> tuple[tuple[str, str], ...]:
    """(LookupName, reason) for each lookup whose status disagrees with its value set.

    An Open field has no standard values and every other field has at least one. Fields that share
    a lookup share its status (proposed). A lookup with several problems is listed once, with every
    reason. Fields that name no lookup are not checked here, and neither are lookups no field names.
    """
    counts: dict[str, int] = defaultdict(int)
    for value in _index(version.lookups, "lookup value").values():
        counts[value.lookup_name] += 1
    fields_by_lookup: dict[str, list[Field]] = defaultdict(list)
    for field in _index(version.fields, "field").values():
        if field.lookup_name:
            fields_by_lookup[field.lookup_name].append(field)
    problems: list[tuple[str, str]] = []
    for name in sorted(fields_by_lookup):
        fields = sorted(fields_by_lookup[name], key=lambda f: f.key)
        count = counts.get(name, 0)
        reasons = []
        opened = [f.key for f in fields if f.lookup_status == OPEN]
        listed = [f.key for f in fields if f.lookup_status != OPEN]
        if count and opened:
            reasons.append(f"{', '.join(opened)} Open, but the lookup has {count} standard values")
        if not count and listed:
            reasons.append(f"{', '.join(listed)} not Open, but the lookup has no standard values")
        if len({f.lookup_status for f in fields}) > 1:
            statuses = ", ".join(f"{f.key} {f.lookup_status or '(blank)'}" for f in fields)
            reasons.append(f"fields that share the lookup have different statuses: {statuses}")
        if reasons:
            problems.append((name, "; ".join(reasons)))
    return tuple(problems)


# Names in one lookup that compare equal once case, spaces and punctuation are ignored, in published
# versions. The comparison drops the sign of a number, so these are the known exceptions to the rule
# that no two standard names compare equal; any other group is a problem.
KNOWN_NAME_COLLISIONS = frozenset({
    ("HoursDaysOfOperation", frozenset({"Open -8 Hours/Day", "Open 8 Hours/Day", "Open 8+ Hours/Day"})),
    *(("IanaTimeZoneValues", frozenset({f"Etc/GMT+{hours}", f"Etc/GMT-{hours}"})) for hours in range(1, 13)),
})


def name_collisions(version: DdVersion) -> tuple[tuple[str, tuple[str, ...]], ...]:
    """(model or lookup, names) for each group of names in one model or one lookup that compare equal
    the way RESO compares names, other than the known exceptions. Two such names cannot be told apart
    when a provider's value is matched to the standard."""
    groups: dict[tuple[str, str], set[str]] = defaultdict(set)
    for field in _index(version.fields, "field").values():
        groups[(field.model, _normal(field.name))].add(field.name)
    for value in _index(version.lookups, "lookup value").values():
        groups[(value.lookup_name, _normal(value.value))].add(value.value)
    return tuple((container, tuple(sorted(names))) for (container, _), names in sorted(groups.items())
                 if len(names) > 1 and (container, frozenset(names)) not in KNOWN_NAME_COLLISIONS)


MODIFICATION_TIMESTAMP = "ModificationTimestamp"


def model_problems(version: DdVersion) -> tuple[tuple[str, str], ...]:
    """(ModelName, reason) for each model whose Model row disagrees with the fields or with OData.

    A Resource is an OData entity type, which must have a key, and a key property cannot be null. A
    Shape is a complex type, which needs none, though RESO may name one. A ModificationTimestamp
    cannot be null. Every model the fields name has a Model row, and every Model row has fields.
    Only a layout with a Model tab states these, so a legacy version has no problems here.
    """
    models = _index(version.models, "model")
    if all(model.synonyms is None for model in models.values()):
        return ()
    fields: dict[str, dict[str, Field]] = defaultdict(dict)
    for field in _index(version.fields, "field").values():
        fields[field.model][field.name] = field
    problems: dict[str, list[str]] = defaultdict(list)
    for name, model in sorted(models.items()):
        own = fields.get(name, {})
        if not own:
            problems[name].append("a Model row with no fields")
        keys = [k.strip() for k in model.key_fields.split(",") if k.strip()]
        if not keys and model.model_type == "Resource":
            problems[name].append("a Resource is an OData entity type, which must have a key; "
                                  "PrimaryKeyFieldKeys is blank")
        for key in keys:
            if key not in own:
                problems[name].append(f"PrimaryKeyFieldKeys names {key}, which is not one of its fields")
            elif own[key].nullable is not False:
                problems[name].append(f"key {key} can be null (NullableYN is not FALSE); an OData key cannot")
        stamp = own.get(MODIFICATION_TIMESTAMP)
        if stamp is not None and stamp.nullable is not False:
            problems[name].append(f"{MODIFICATION_TIMESTAMP} can be null (NullableYN is not FALSE)")
    for name in sorted(fields.keys() - models.keys()):
        problems[name].append(f"fields name the model {name}, which has no Model row")
    return tuple((name, "; ".join(reasons)) for name, reasons in sorted(problems.items()))


# --- change sets -----------------------------------------------------------------------------------------------


def _known_levels(changes: Iterable[Change]) -> None:
    unknown = sorted({c.level for c in changes} - {*LEVELS, FLAGGED})
    if unknown:
        raise ValueError(f"levels {unknown} are not {', '.join(LEVELS)} or {FLAGGED}")


def release_level(changes: tuple[Change, ...]) -> str:
    """The version bump a change set requires: the most severe level among its changes. A flagged
    change has no level until a person rules on it, so it does not count."""
    _known_levels(changes)
    return max((c.level for c in changes if c.level != FLAGGED), key=LEVELS.index, default=PATCH)


def minor_violations(changes: tuple[Change, ...]) -> tuple[Change, ...]:
    """The changes a minor version may not ship: anything breaking or MAJOR.

    A flagged change is not one: whether it breaks anything is not known, and `flagged` lists it for a
    person. A definition change also waits for a person, to judge whether the new wording changes the
    meaning, but it is a PATCH until that person says otherwise.
    """
    _known_levels(changes)
    return tuple(c for c in changes if c.level != FLAGGED and (c.breaking or c.level == MAJOR))


def flagged(changes: tuple[Change, ...]) -> tuple[Change, ...]:
    """The changes no rule decides, for a person to rule on: the unclassified ones and the move
    candidates."""
    _known_levels(changes)
    return tuple(c for c in changes if c.level == FLAGGED)


def unsupported_changes(changes: tuple[Change, ...], old: DdVersion, new: DdVersion) -> tuple[Change, ...]:
    """Change rows that no difference between the two versions supports.

    A correction to one provider's mapping is a compliance matter, not a change to the standard, so
    it has no place in a version's change set.
    """
    supported = set(classify(old, new))
    return tuple(c for c in changes if c not in supported)


# --- Notes and Guidance -------------------------------------------------------------------------------------------

_HEADING = re.compile(r"(\*\*)?DD (\d+)\.(\d+) Considerations:(\*\*)?")
_NAMES_A_VERSION = re.compile(r"\bDD\s*\d", re.IGNORECASE)
_MENTIONS_CONSIDERATIONS = re.compile(r"consideration", re.IGNORECASE)
_MARKED = re.compile(r"\b(provisional|draft)\b", re.IGNORECASE)
_ITEM = "- "


def _heading(line: str) -> re.Match | None:
    match = _HEADING.fullmatch(line)
    return match if match and match.group(1) == match.group(4) else None


def _reads_as_heading(line: str) -> bool:
    """A line that is not the exact heading but names a DD version and considerations."""
    return (not line.startswith(_ITEM) and _heading(line) is None
            and bool(_MENTIONS_CONSIDERATIONS.search(line)) and bool(_NAMES_A_VERSION.search(line)))


def considerations_problems(notes: str, sheet_version: str) -> tuple[str, ...]:
    """Problems with the version-consideration blocks in a Notes and Guidance cell.

    A block opens with a line `DD X.0 Considerations:` naming a later major version, lists its items
    one per line, and marks every item provisional or draft until that version is ratified.

    The heading may be bold. Any other line that names a DD version and considerations is reported,
    so a reworded heading cannot pass as prose. A block runs from its heading to the next blank line
    or heading; every line in it is an item starting with "- ", and there is one block per version.
    """
    sheet = version_key(sheet_version)
    if not sheet:
        raise ValueError("the sheet version is required")
    lines = [line.strip() for line in (notes or "").splitlines()]
    problems: list[str] = []
    first_block: dict[str, int] = {}
    number = 0
    while number < len(lines):
        line = lines[number]
        heading = _heading(line)
        if heading is None:
            if _reads_as_heading(line):
                problems.append(f"line {number + 1}: {line!r} is not a heading of the form 'DD X.0 Considerations:'")
            number += 1
            continue
        target = f"{heading.group(2)}.{heading.group(3)}"
        where = f"line {number + 1}: DD {target} Considerations"
        if heading.group(3) != "0":
            problems.append(f"{where}: names a minor version; a block names a major version, X.0")
        elif int(heading.group(2)) <= sheet[0]:
            problems.append(f"{where}: names a version that is not a later major version than DD {sheet_version}")
        if target in first_block:
            problems.append(f"{where}: a second block for DD {target}; the first is on line {first_block[target]}")
        first_block.setdefault(target, number + 1)
        items = 0
        number += 1
        while number < len(lines) and lines[number] and not _heading(lines[number]) \
                and not _reads_as_heading(lines[number]):
            if lines[number].startswith(_ITEM):
                items += 1
                if not _MARKED.search(lines[number]):
                    problems.append(f"line {number + 1}: an item not marked provisional or draft")
            else:
                problems.append(f"line {number + 1}: not a list item; each item is one line starting with '- '")
            number += 1
        if not items:
            problems.append(f"{where}: no items")
    return tuple(problems)


# --- Seeding -----------------------------------------------------------------------------------------------------


@dataclass(frozen=True)
class SeedLink:
    """One replacement link: a current element and the element that replaces it in a later major
    version. It is stored like any other variation, with the Data Dictionary reference metadata as
    its originating system, the current version as its version and `future_version` as its target.
    """

    current: str
    future: str
    future_version: str


def seeding_problems(links: tuple[SeedLink, ...]) -> tuple[str, ...]:
    """Problems with a seeding document: every future element must name its current prerequisite.

    A link also names two different elements and a later major version, X.0, and is listed once.
    """
    problems: list[str] = []
    seen: set[SeedLink] = set()
    for number, link in enumerate(links, start=1):
        where = f"link {number} ({link.current or '(none)'} to {link.future or '(none)'})"
        if not link.current.strip():
            problems.append(f"{where}: no current element; a future element names the element it replaces")
        if not link.future.strip():
            problems.append(f"{where}: no future element")
        if link.current.strip() and link.current == link.future:
            problems.append(f"{where}: links an element to itself")
        try:
            target = version_key(link.future_version)
        except ValueError:
            problems.append(f"{where}: {link.future_version!r} is not a version")
        else:
            if not target:
                problems.append(f"{where}: no future version")
            elif len(target) != 1:
                problems.append(f"{where}: DD {link.future_version} is not a major version, X.0")
        if link in seen:
            problems.append(f"{where}: listed twice")
        seen.add(link)
    return tuple(problems)


def required_side(link: SeedLink, tested_version: str) -> str:
    """The element a system tested on `tested_version` must have: the current element below the
    future version, and the replacement from the future version on."""
    tested, target = version_key(tested_version), version_key(link.future_version)
    if not tested or not target:
        raise ValueError("the tested version and the link's future version are both required")
    return link.future if tested >= target else link.current


def coexistence_problems(link: SeedLink, tested_version: str, served: frozenset[str]) -> tuple[str, ...]:
    """Problems when a system serves one side of a link without the side its version requires.

    Below the future version a system that serves the future element must also serve the current
    one. From the future version on the condition reverses: a system that serves the past element
    must also serve its replacement.
    """
    required = required_side(link, tested_version)
    other = link.current if required == link.future else link.future
    if other in served and required not in served:
        return (f"serves {other} without {required}, which DD {tested_version} requires alongside it",)
    return ()


# --- Change Log ----------------------------------------------------------------------------------------------------


@dataclass(frozen=True)
class ChangeLogRow:
    """One row of the Change Log tab."""

    change_type: str  # Addition, Modification or Deprecation
    element_type: str  # Model, Resource, Shape, Field or Lookup
    model: str = ""
    field: str = ""
    lookup_name: str = ""
    lookup_value: str = ""
    attribute: str = ""  # for a Modification: the attribute that changed
    version: str = ""


ADDITION = "Addition"
MODIFICATION = "Modification"
DEPRECATION = "Deprecation"
_CHANGE_TYPES = {"addition": ADDITION, "modification": MODIFICATION, "deprecation": DEPRECATION}
_ELEMENT_TYPES = {"model": "model", "resource": "model", "shape": "model", "field": "field", "lookup": "value"}


def _attribute(name: str) -> str:
    """An attribute name as the Change Log may write it: without case, spaces, punctuation or a
    final s, and under its current column name."""
    text = "".join(ch for ch in name.casefold() if ch.isalnum())
    text = text[:-1] if text.endswith("s") else text
    return _ATTRIBUTE_ALIASES.get(text, text)


_ATTRIBUTE_ALIASES = {
    "sourceresource": "sourcemodelname",
    "resourcename": "modelname",
    "datatype": "simpledatatype",
    "sugmaxlength": "suggestedlength",
    "sugmaxprecision": "suggestedprecision",
}
# The attributes `classify` compares, so a Change Log row about one of them needs a change behind it.
_COMPARED_ATTRIBUTES = frozenset(_attribute(name) for name in (
    MODEL_NAME, STANDARD_NAME, STANDARD_LOOKUP_VALUE, LOOKUP_NAME, "LegacyODataValue", "SimpleDataType",
    "CollectionYN", "SourceModelName", "LookupStatus", "ModelType", "Definition", "DisplayName", "Synonyms",
    "ElementStatus", "NullableYN", "ExpandableYN", "PrimaryKeyFieldKeys", "ModificationTimestampFieldKey",
    "ReplacedBy"))
# Attributes `classify` does not compare. A Change Log row about one is not checked either way.
_UNCOMPARED_ATTRIBUTES = frozenset(_attribute(name) for name in (
    "PropertyTypes", "References", "SuggestedLength", "SuggestedPrecision", "SuggestedScale", "Payloads",
    "Groups", "BEDES", "RepeatingElement", "FrenchCanadianDisplayName", "SpanishDisplayName",
    "FrenchCanadianLookupValue", "SpanishLookupValue", "RecordId", "LegacyRecordId", "LookupId",
    "LegacyLookupId", "LookupNameId", "LegacyLookupNameId", "ModelKey", "TargetResourceKey",
    "SourceResourceKey", "WikiPageTitle", "WikiPageUrl", "WikiPageId", "StatusChangeDate",
    "ModificationTimestamp", "AddedInVersion"))


def _key_parts(element: str, kind: str) -> tuple[str, ...]:
    if kind == "value":
        return tuple(element.split(":", 1))
    if kind == "field":
        return tuple(element.split(".", 1))
    return (element,)


def _key_kind(key: str) -> str:
    return "value" if ":" in key else "field" if "." in key else "model"


def _expected_rows(change: Change) -> list[set[tuple]]:
    """The rows a change needs: each set lists the rows that would record one part of it."""
    kind = _element_kind(change)
    key = _key_parts(change.element, kind)
    if change.kind == ADD:
        return [{(ADDITION, kind, key, "")}]
    if change.kind in (SOFT_DEPRECATE, REMOVE_FROM_CLOSED):
        rows = {(DEPRECATION, kind, key, "")}
        if change.attribute == "ElementStatus":
            rows.add((MODIFICATION, kind, key, _attribute("ElementStatus")))
        return [rows]
    if change.kind in (REPLACE, MOVE, VALUE_MOVE):
        return [{(ADDITION, _key_kind(change.new), _key_parts(change.new, _key_kind(change.new)), "")}]
    if change.kind == MOVE_CANDIDATE:
        return [{(ADDITION, _key_kind(change.new), _key_parts(change.new, _key_kind(change.new)), "")},
                {(DEPRECATION, _key_kind(change.old), _key_parts(change.old, _key_kind(change.old)), "")}]
    attribute = _attribute(change.attribute)
    rows = {(MODIFICATION, kind, key, attribute)}
    if change.kind == RECASE and change.attribute != "LegacyODataValue":
        old_key = key[:-1] + (change.old,)
        rows.add((MODIFICATION, kind, old_key, attribute))
    return [rows]


def _row_key(row: ChangeLogRow) -> tuple[tuple | None, str]:
    """(the row as a key, '') or (None, the problem with it), or (None, '') for a row about an
    attribute `classify` does not compare."""
    change_type = _CHANGE_TYPES.get(row.change_type.strip().casefold())
    kind = _ELEMENT_TYPES.get(row.element_type.strip().casefold())
    if change_type is None:
        return None, f"change type {row.change_type!r} is not Addition, Modification or Deprecation"
    if kind is None:
        return None, f"element type {row.element_type!r} is not Model, Resource, Shape, Field or Lookup"
    if kind == "value" and not row.lookup_value.strip():
        kind = "lookup"
    parts = {"model": (row.model,), "field": (row.model, row.field), "value": (row.lookup_name, row.lookup_value),
             "lookup": (row.lookup_name,)}[kind]
    parts = tuple(part.strip() for part in parts)
    if not all(parts):
        needed = {"model": "a model", "field": "a model and a field", "value": "a LookupName and a value",
                  "lookup": "a LookupName"}[kind]
        return None, f"a {row.element_type} row needs {needed}"
    attribute = ""
    if change_type == MODIFICATION:
        if not row.attribute.strip():
            return None, "a Modification row names no attribute"
        attribute = _attribute(row.attribute)
        if attribute in _UNCOMPARED_ATTRIBUTES:
            return None, ""
        if attribute not in _COMPARED_ATTRIBUTES:
            return None, f"attribute {row.attribute!r} is not one the Data Dictionary has"
    return (change_type, kind, parts, attribute), ""


def _describe_row(row: ChangeLogRow) -> str:
    names = [row.model, row.field, row.lookup_name, row.lookup_value]
    element = " ".join(part for part in names if part.strip())
    attribute = f" {row.attribute}" if row.attribute.strip() else ""
    return f"Change Log row {row.change_type} {row.element_type} {element}{attribute} (DD {row.version or '?'})"


def changelog_problems(changes: tuple[Change, ...], rows: tuple[ChangeLogRow, ...], version: str) -> tuple[str, ...]:
    """Disagreements between a version's changes and its Change Log rows.

    The Change Log is part of the standard's record, so every change in `version` needs a row, and
    every row for `version` needs a change behind it.

    A row matches a change by its change type, element and, for a Modification, attribute. A
    replacement and a move are recorded as the addition of the new element; a move candidate as the
    addition of one and the deprecation of the other; a respelling under either spelling. A lookup
    value row names its LookupName. Rows about attributes the classifier does not compare, such as
    PropertyTypes and References, are not checked.
    """
    target = version_key(version)
    if not target:
        raise ValueError("the version is required")
    problems: list[str] = []
    here: dict[tuple, ChangeLogRow] = {}
    elsewhere: dict[tuple, list[str]] = defaultdict(list)
    for row in rows:
        try:
            row_version = version_key(row.version)
        except ValueError:
            problems.append(f"{_describe_row(row)}: {row.version!r} is not a version")
            continue
        if not row_version:
            problems.append(f"{_describe_row(row)}: no version")
            continue
        key, problem = _row_key(row)
        if row_version != target:
            if key is not None:
                elsewhere[key].append(row.version)
            continue
        if problem:
            problems.append(f"{_describe_row(row)}: {problem}")
        elif key is not None:
            here.setdefault(key, row)
    expected: set[tuple] = set()
    for change in changes:
        for needed in _expected_rows(change):
            expected |= needed
            if needed & here.keys():
                continue
            later = sorted({v for key in needed for v in elsewhere.get(key, [])}, key=version_key)
            hint = f"; a row for DD {', '.join(later)} records it" if later else ""
            problems.append(f"{change.kind} {change.element} {change.attribute}: no Change Log row for DD {version}{hint}")
    for key, row in here.items():
        if key not in expected:
            problems.append(f"{_describe_row(row)}: no change in DD {version} is behind it")
    return tuple(problems)
