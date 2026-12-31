# Changing a Field's LookupStatus

A field's `LookupStatus` says what kind of value set is attached to it. Changing it, in either direction, is a type change, and so a MAJOR change under [`versioning.md`](../../../versioning.md): "A standard field has a type change." This note gives the reasoning for each direction, the cases in the published Data Dictionary and what the version-evolution tooling reports.

## The Three Kinds of Set

From least to most closed:

| LookupStatus | Standard values | A provider may send | A consumer can rely on |
|---|---|---|---|
| Open | None; the provider supplies its own | Its own values | Nothing beyond the field's definition |
| Open with Enumerations | A standard list the provider may extend | Standard values and its own | Standard values mean what the Data Dictionary says; other values may appear |
| Locked with Enumerations | A closed standard list | Standard values only | Every value is a standard value |

The status is part of the field's type, as its data type is. A consumer reads a field against a kind of set, so changing the kind changes how the field is read, even when no value changes.

## Toward Closed: Less to More Closed

Moving toward closed breaks providers: values they send today can stop conforming.

- **Open to Open with Enumerations.** A standard list appears on a field that providers have filled with their own values. It adds testing rules to an existing element, which `versioning.md` lists as MAJOR, and it matches the published type-change example of a string becoming an enumeration. It also works like an addition, since a new standard value can collide with a value a provider already uses.
- **Open with Enumerations to Locked with Enumerations.** This closes the field. In the words of `versioning.md`, "providers that have options outside of what's in the standard will fail." A value with no standard equivalent moves to a separate local field, mapped to the standard value where it can be, the way MlsStatus carries what StandardStatus cannot.
- **Open to Locked with Enumerations.** Both at once.

Published cases:

- Property.ArchitecturalStyle, DD 2.0: Open with no standard values, to Open with Enumerations with 44.
- Property.StreetSuffix, DD 2.1: Open with no standard values, to Open with Enumerations with 206.

## Toward Open: More to Less Closed

Moving toward open breaks consumers: what they could rely on stops holding.

- **Locked with Enumerations to Open with Enumerations.** A consumer that only had to support a fixed list must now support values outside it: the field goes from a fixed list to potentially anything. A provider may then extend the list. In a multi-value field its own values go alongside the standard values. In a single-value field a value that is not a standard value goes in a separate local field, mapped to the standard value where it can be.
- **Open with Enumerations to Open.** The standard list is withdrawn. A consumer can no longer rely on any value carrying the meaning the Data Dictionary gives it, and certification no longer tests the values.
- **Locked with Enumerations to Open.** Both at once.

Published case:

- OUID.OrganizationSocialMediaType, DD 2.0: Open with Enumerations to Open, and back to Open with Enumerations in DD 2.1. See the next section.

## The Status and the List Must Agree

A status that does not match its value set is a sheet error, to fix before release:

1. **An Open field has no standard values, and every other field has at least one.** Media.MediaStatus in DD 2.1 is Open with five standard values.
2. **Fields that share a lookup share its status** (proposed), since the status describes the set. In DD 2.0, OUID.OrganizationSocialMediaType was Open while the other six fields on the SocialMediaType lookup were Open with Enumerations. DD 2.1 restored it. It is the only shared lookup with mixed statuses in DD 1.7, 2.0 or 2.1.

A correction is still reported as a type change, because a system built to the published status sees one. The decision on a correction is made with the release, on that report.

## Adding a Value and Adding a Disallowed Synonym

Adding a standard value to an existing lookup is MINOR, even though a provider may already send a local value with the same meaning and will have to map it. The Data Dictionary reserves the right to standardize anything that is not yet standard, since its names are RESO's namespace. Standardizing a value adds a new element and a testing rule for that new element: values that look like it or mean the same thing map to it. No rule changes on an existing element.

A disallowed synonym standardizes nothing. The synonym is not a standard element and does not become one. Adding it declares a local name that is never allowed on an existing element, so a provider that uses the name has to change its API, with no period in which the old name and the new one coexist. Removing it changes the testing rules on an existing element: a name that used to fail now passes, so a consumer that never had to handle it now does. Both are MAJOR.

The synonym changes run in the same two directions as the status changes:

| Direction | LookupStatus | Disallowed synonyms | Who it breaks |
|---|---|---|---|
| Toward closed | Open to Open with Enumerations; Open with Enumerations to Locked with Enumerations | A synonym is added | Providers: what they send today can stop conforming |
| Toward open | Locked with Enumerations to Open with Enumerations; Open with Enumerations to Open | A synonym is removed | Consumers: a case they never had to handle can now appear |

Published case: Property.ListPrice and Property.ClosePrice, DD 2.0: CurrentPrice removed from the synonyms.

A lookup value's synonyms are different again: they are allowed alternate names, not disallowed ones, and no rule yet says what adding or removing one is.

## What the Tooling Reports

`dd_evolution.classify` reports every `LookupStatus` change as a `type-change` on the attribute `LookupStatus`, MAJOR and breaking, so a minor version cannot ship one unnoticed. When a lookup opens, the change also carries what a provider may do: `parallel` for a multi-value field and `local-field` for a single-value field. `lookup_status_problems` reports the two agreement checks above for a single version.

A disallowed synonym that is added is a `synonym-added` change, MAJOR, breaking and `cannot-coexist`; one that is removed is a `synonym-removed` change, MAJOR and breaking. An added standard value is an `add`, MINOR. A change to a lookup value's synonyms is `unclassified` and needs review until a rule covers it.
