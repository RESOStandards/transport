# CLAUDE.md — transport

This repo hosts the **RESO Data Dictionary reference sheets**, the [transport.reso.org](https://transport.reso.org) site, and Replication Cookbook Process (RCP) drafts. It is **public**.

## What lives here

- `references/dd/RESODataDictionary-{1.7,2.0,2.1}.xlsx` — canonical DD reference sheets, the source of truth for DD reference metadata.
- `references/dd/CHANGELOG.md` — durable audit trail of every DD sheet revision, with row-level deltas linked to transport tickets.
- `artifacts/` — RCP grammars and working artifacts.
- `.github/pages/` — content for the transport.reso.org site.

## DD XLSX discipline

The DD sheets are the **upstream source of truth** for the entire RESO cert reference data pipeline (reso-tools generator → cert-backend Lambda layer → live cert services). An error here cascades to every downstream consumer.

When mutating any `references/dd/RESODataDictionary-*.xlsx`:

- **openpyxl only.** Never use SheetJS (or any JavaScript XLSX library) to write a DD sheet back to disk. SheetJS write-back strips cell formatting, comments, and merged-cell layout and roughly doubles file size. openpyxl preserves all of that and trims unused metadata. Linter script: [`.reso/tools/dd/lint-dd-sheet.py`](.reso/tools/dd/lint-dd-sheet.py).
- **Lint after every edit.** The linter rewrites the canonical `dd.reso.org` hyperlinks deterministically. Post-lint file size is typically 0.81–0.84× the publisher's original; meaningfully larger sizes indicate non-openpyxl rewriting and should be investigated.
- **Generate diffs at the end of the cycle.** After the lint pass, the JSON regeneration, and the adversarial review checks have all passed cleanly, generate the row-level diffs as the *final* artifact of the cycle:
  - XLSX diff via [`.reso/tools/dd/diff-dd-sheet.py`](.reso/tools/dd/diff-dd-sheet.py) — emits markdown suitable for the PR comment AND for the `CHANGELOG.md` entry (`--changelog` flag).
  - JSON diff between the regenerated JSON and the prior published JSON — the projection delta. Useful as a sanity check that the JSON matches the XLSX edits faithfully (the JSON delta should be a clean projection of the XLSX delta).

  The ordering is load-bearing: diffs come *after* adversarial review passes, not before. A diff produced from a state that fails review is misleading — it captures content that may not survive the cycle. The diff is the artifact of a *clean* cycle, not a working-state preview. Generating it last makes the diff itself an audit trail that the review steps before it passed.

  Until the GH Actions automation lands (transport [#208](https://github.com/RESOStandards/transport/issues/208)), this step is manual: after the cycle passes review, run `diff-dd-sheet.py` locally and post the markdown output as a comment on the PR so reviewers see the row-level deltas without having to read the binary XLSX diff.

- **CHANGELOG.md entry on every revision.** Each XLSX change gets a row-level breakdown in `references/dd/CHANGELOG.md`, linked to the originating transport ticket. The CHANGELOG entry is generated from the same diff tool's `--changelog` output during the end-of-cycle diff step. Silent edits without a changelog entry mislead downstream consumers about coverage.

The full set of fitness principles the downstream JSON projection must satisfy lives at [`.reso/tools/dd/dd-reference-fitness-principles.md`](.reso/tools/dd/dd-reference-fitness-principles.md). Read it before authoring an XLSX edit that touches structural columns (`SourceResource`, `LookupName`, `SimpleDataType`, `LookupStatus`).

## DD reference tooling and JSON generation

All DD reference tooling lives in [`.reso/tools/dd/`](.reso/tools/dd/). The XLSX side is **Python** (openpyxl); the **reference EDMX generator** ([`generate-reference-edmx.mjs`](.reso/tools/dd/generate-reference-edmx.mjs)) is **Node**, calling reso-common's `generateEdmx`. It previously lived in reso-tools and was sparse-checked-out by CI; it now lives here so the build owns the source it operates on. Python for the XLSX side because openpyxl is the only library that preserves cell formatting, comments, and merged cells on write (SheetJS strips them); Node for the EDMX side because `generateEdmx` is the shared JS generator (`@reso-standards/reso-common`, pinned in `package.json`) the reference server uses too. Heterogeneous runtime is fine — correct ownership matters more: transport owns the reference artifacts (#219).

**Automated — the [`generate-dd-json`](.github/workflows/generate-dd-json.yml) workflow** runs on any change to `references/dd/RESODataDictionary-*.xlsx`:

- Regenerates `references/dd/json/dd-{ver}.json` from each XLSX via `generate-reference-metadata.py` (one shared `generatedOn` per build).
- Renders the reference EDMX (`references/dd/edmx/dd-{ver}-{rep}.xml`, rep ∈ {lookup-resource, enum}) from each JSON via `generate-reference-edmx.mjs` (reso-common's `generateEdmx`).
- Validates each sheet with `dd-sheet-linter.py` (gates on errors) and runs `check-dd-reference-fitness.py` over the generated JSON (gates on failures).
- **On a pull request:** commits the regenerated JSON back to the **PR branch** — so it lands on `main` through the PR, never a direct push to protected `main` — and posts the per-version counts and the lint report as comments, so issues are fixable in-branch before merge.
- **On merge to `main`:** re-runs generate + lint + fitness as a post-merge check, committing nothing.

**The tools** (all Python + openpyxl):

| Tool | Role |
|---|---|
| `generate-reference-metadata.py` | XLSX → `dd-{ver}.json` reference metadata. |
| `check-dd-reference-fitness.py` | Fitness checks on the generated JSON (principles in `dd-reference-fitness-principles.md`). |
| `dd-sheet-linter.py` | Read-only **validation** of an XLSX, in the per-version layout (Fields, Lookups) or the version 2 layout (Model, Field, Lookup): structure, PascalCase, duplicates, Unicode cleanliness, empty enumerations, synonym collisions, the SimpleDataType/LookupStatus agreement check, no leading or trailing whitespace in any cell, OData simple identifiers for model and field names, exact LookupName joins, names that differ only by case, and, with `--release`, the acronym convention for new names and Draft status for rows added after the release. |
| `lint-dd-sheet.py` | The **writer**: normalizes an XLSX in place — canonical `dd.reso.org` URLs and whitespace trim. openpyxl, never SheetJS. |
| `diff-dd-sheet.py` | Row-level XLSX/JSON diffs (markdown for PR comments and `CHANGELOG.md`). |
| `dd_model.py` | Library: reads a DD version from either sheet layout or either JSON shape into one shape, so a change of layout never reads as a change to the standard. |
| `dd_evolution.py` | Library: the version break test. Classifies every difference between two versions with the release level it requires (PATCH, MINOR or MAJOR) and what a provider may do while the element changes, then checks a version's Change Log, its LookupStatus agreement and its seeding links. The reasoning for LookupStatus changes is in `dd-lookup-status-changes.md`. |

Validation (read-only) and normalization (write) are deliberately separate tools: `dd-sheet-linter.py` reports, `lint-dd-sheet.py` writes.

**Setup and manual runs** (one-time venv, git-ignored; then from the repo root):

```bash
python3 -m venv .reso/tools/dd/.venv-dd-lint
.reso/tools/dd/.venv-dd-lint/bin/pip install -r .reso/tools/dd/requirements.txt pytest
PY=.reso/tools/dd/.venv-dd-lint/bin/python

# Generate + fitness (what the workflow runs)
$PY .reso/tools/dd/generate-reference-metadata.py references/dd/RESODataDictionary-2.1.xlsx 2.1 references/dd/json/dd-2.1.json
$PY .reso/tools/dd/check-dd-reference-fitness.py references/dd/json/dd-*.json

# Validate a sheet (read-only), then normalize it (write)
$PY .reso/tools/dd/dd-sheet-linter.py references/dd/RESODataDictionary-2.1.xlsx
$PY .reso/tools/dd/dd-sheet-linter.py path/to/version-2-layout.xlsx --release 2.2   # adds the new-name and status checks
$PY .reso/tools/dd/lint-dd-sheet.py references/dd/RESODataDictionary-2.1.xlsx 2.1

# Tests
$PY -m pytest .reso/tools/dd/
```

## Pre-publish review

Non-trivial PRs against `references/dd/` are reviewed against codified invariants before they reach the cert backend's publish gate. The review applies a high-precision discipline against a private review framework — the framework itself is RESO review IP and lives in a separate private location, so this CLAUDE.md does not reproduce it. PR authors don't need to invoke the review themselves; it runs on the maintainer side before merge.

If you author a DD sheet PR, the **most useful upstream signal** for the review is a clear PR body that:

- Links the originating transport ticket(s) (`#N`).
- Lists the row-level deltas you're introducing (added / removed / modified per tab).
- Notes any documented version-rename or resource-consolidation that explains a cross-version asymmetry.
- States which version files are touched (1.7, 2.0, 2.1).

A PR body in that shape lets the pre-publish review focus its attention precisely; vague PR bodies force the review to reconstruct intent from the diff alone, which can cost reviewer attention on legitimate work.

## Don't

- Don't hand-edit `WikiPageUrl` cells. They are deterministically rewritten by the lint script; manual edits create drift the linter would correct anyway.
- Don't bypass the lint pass before commit. Even small XLSX edits should go through `lint-dd-sheet.py` so the resulting file shape is canonical.
- Don't update `references/dd/CHANGELOG.md` manually with hand-written deltas when the diff tool can generate them; the tool's output is consistent and reviewable.
- Don't add a new lookup or field row without confirming the corresponding canonical URL exists (or will exist) at [dd.reso.org](https://dd.reso.org). Broken canonical URLs ripple through every consumer.

## Related

- [`reso-tools`](https://github.com/RESOStandards/reso-tools) — consumes the generated `dd-{ver}.json` as cert-runner reference metadata. The DD generation, lint, and fitness tooling lives here in [`.reso/tools/dd/`](.reso/tools/dd/).
- [`dd.reso.org`](https://dd.reso.org) — authoritative published DD content, derived from these sheets.
