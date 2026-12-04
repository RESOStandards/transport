# RESO Validation Expression

A parser for RESO Validation Expressions ([RCP-19](https://github.com/RESOStandards/transport/blob/main/proposals/validation-expressions.md)) and a two-way transpiler between Validation Expressions and the [Common Expression Language](https://github.com/google/cel-spec) (CEL).

This package is a proof of concept kept with the transport artifacts. It is not published to npm.

```text
Status .IN. ('Active', 'Pending') .AND. ListPrice != LAST ListPrice
Status in ['Active', 'Pending'] && ListPrice != LAST.ListPrice
```

The first line is a Validation Expression and the second is its CEL form. Each can be produced from the other.

## Usage

```ts
import { celToVe, veToCel } from '@reso-standards/validation-expression';

const cel = veToCel("Status .IN. ('Active') .AND. .NOT. CloseDate = .EMPTY.");
// { ok: true, output: "Status in ['Active'] && !(CloseDate == EMPTY)", ast: { ... } }

const ve = celToVe("Status in ['Active'] && !(CloseDate == EMPTY)");
// { ok: true, output: "Status .IN. LIST('Active') .AND. .NOT. CloseDate = .EMPTY.", ast: { ... } }
```

Both functions are pure. They take text and return a result, and they do not throw on bad input. A failure carries every error that was found, each with a code, a message and a position:

```ts
celToVe('ListPrice > 0 && listing.price > 0');
// {
//   ok: false,
//   errors: [{
//     code: 'not-expressible',
//     language: 'cel',
//     message: 'Field selection (.price) on anything but LAST is not expressible as a Validation Expression',
//     position: { line: 1, column: 25, offset: 24 }
//   }]
// }
```

| Function | Input | Result |
|---|---|---|
| `veToCel(text)` | A Validation Expression | The CEL, or the syntax errors |
| `celToVe(text)` | CEL | The Validation Expression, the syntax errors or one `not-expressible` error for each CEL construct that has no Validation Expression form |
| `parseValidationExpression(text)` | A Validation Expression | The syntax tree, or the syntax errors |
| `parseCel(text)` | CEL | The syntax tree, or the errors |
| `printCel(tree)` | A syntax tree | CEL |
| `printValidationExpression(tree)` | A syntax tree | A Validation Expression |

There are two error codes. `syntax-error` means the input is not a sentence of its grammar. `not-expressible` means the input is valid CEL that a Validation Expression cannot say. In a position, `line` and `column` start at 1 and `offset` starts at 0.

## What the Transpiler Guarantees

- Every expression the Validation Expression grammar parses has a CEL form.
- That CEL reads back into the same syntax tree. The tree is what is compared, not the text: `Status .IN. ('Active')` comes back as `Status .IN. LIST('Active')`, the same expression in the unambiguous spelling.
- `celToVe` accepts the CEL that `veToCel` writes and the functions and variables of the CEL environment. Any other CEL is reported, not guessed at.

The transpiler translates syntax. It does not evaluate expressions, and it does not settle how a CEL evaluator should compute what RCP-19 leaves open. [`doc/MAPPING.md`](doc/MAPPING.md) lists those points under "What the Mapping Does Not Settle".

## Documents

| Document | Contents |
|---|---|
| [`doc/MAPPING.md`](doc/MAPPING.md) | Every Validation Expression construct with its CEL form and the reverse, the environment the CEL side declares and the CEL that has no Validation Expression form |
| [`grammar/DEVIATIONS.md`](grammar/DEVIATIONS.md) | Every difference between the ratified RCP-19 grammar and the corrected copy this package parses with, each with an input and the text it follows |

## The One-Item List

The ratified grammar inherited an ambiguity from RETS 1.9: `(x)` is both a parenthesized expression and a list of one item. This package resolves it with one rule.

- From a Validation Expression to CEL, one parenthesized item is grouping. No items, or two or more, is a list. `LIST(...)` and `SET(...)` are collections of any size. A literal on the list side of `.IN.` or `.CONTAINS.` counts as a list of one item, as RETS 1.9 read it, so `x .IN. ('A')` becomes `x in ['A']`.
- From CEL to a Validation Expression, a list is always written `LIST(...)`. `[y]` becomes `LIST(y)`, never `(y)`.

## Dependencies

The package has one runtime dependency and one development dependency. Both were checked on 2026-12-01, before either was added, against the "New Dependencies" list in the repository's `CLAUDE.md`. Both versions are pinned exactly, so a later release cannot enter a build through `npm install`.

| Check | `antlr4ng` 3.0.16 | `antlr-ng` 1.0.10 |
|---|---|---|
| Role | Runtime for the generated parsers (dependency) | Parser generator, written in TypeScript, needs no Java (development dependency) |
| `npm audit` | 0 vulnerabilities | 0 vulnerabilities |
| License | BSD-3-Clause | MIT |
| Weekly downloads (2026-11-24 to 2026-11-30) | 593,567 | 91,852 |
| Last publish | 2025-03-03 | 2025-06-12 |
| Source repository | `mike-lischke/antlr4ng`, last push 2026-08-13, not archived | `antlr-ng/antlr-ng`, last push 2026-11-30, not archived |
| Direct dependencies | 0 | 4 (`antlr4ng`, `commander`, `stringtemplate4ts`, `unicode-properties`) |
| Packages installed in total | 1 | 13 |
| Install scripts | None | None |
| Native or WASM modules | None | None |

The 13 packages that `antlr-ng` installs are `antlr-ng`, `antlr4ng` (3.0.16, and 3.0.15 under `stringtemplate4ts`), `base64-js`, `commander`, `fast-printf`, `he`, `luxon`, `pako`, `stringtemplate4ts`, `tiny-inflate`, `unicode-properties` and `unicode-trie`. Each is licensed MIT or BSD-3-Clause.

Two points are recorded for the reader who weighs them differently:

- `CLAUDE.md` prefers MIT or GPL-2.0. `antlr4ng` and `fast-printf` are BSD-3-Clause, a permissive license that the repository's lockfile already carries for other packages.
- The newest release of each package is more than a year old. Both source repositories were active in 2026.

`antlr-ng` is used only by `npm run generate`. The generated parsers are committed, so building, testing and using the package needs only `antlr4ng`.

## Grammars and Generated Parsers

| Grammar | Generated Parser | Use |
|---|---|---|
| [`grammar/ValidationExpression.g4`](grammar/ValidationExpression.g4) | `src/generated/ve/` | The corrected RCP-19 grammar. The package parses Validation Expressions with it. |
| [`grammar/CEL.g4`](grammar/CEL.g4) | `src/generated/cel/` | The CEL grammar from `google/cel-go`, unchanged. The package parses CEL with it. |
| [`grammar/ValidationExpression.ratified.g4`](grammar/ValidationExpression.ratified.g4) | `tests/generated/ratified/` | The ratified RCP-19 grammar, unchanged. Only the tests use its parser, to check each row of [`grammar/DEVIATIONS.md`](grammar/DEVIATIONS.md). |

The generated parsers are committed, so a build needs no generator. To regenerate them after a grammar change:

```bash
npm run generate
```

The script writes the same files on every run from the same grammars. Generated files are excluded from linting and carry a header that names the grammar and the generator version.

## Tests

```bash
npm test
```

| Test File | What It Checks |
|---|---|
| `tests/rcp-19-tests.test.ts` | Every expression in the RCP-19 test file goes to CEL, back to a Validation Expression and to CEL again, with the syntax trees compared at each step |
| `tests/mapping.test.ts` | Every row of every table in `doc/MAPPING.md`, in both directions, read from the document itself |
| `tests/deviations.test.ts` | Every row of `grammar/DEVIATIONS.md` against a parser generated from the ratified grammar and one generated from the corrected grammar, and the points that were kept as ratified |
| `tests/ambiguity.test.ts` | The one-item list: `(x)`, `('A')` on the list side of `.IN.`, `LIST(x)` and `[y]` back to `LIST(y)` |
| `tests/transpiler.test.ts` | Errors and their positions, strings, numbers, dates, timestamps, names and grouping |
| `tests/generated-trees.test.ts` | 2,000 generated syntax trees, each written and read back in both languages |
| `tests/compliance-tests.test.ts` | Every check in Zenlist's public RCP-19 compliance tests, read from a checkout named by `RCP19_COMPLIANCE_TESTS`; skipped without one |
| `tests/expanded-data.test.ts` | Rules over expanded Media and Rooms, evaluated by a CEL runtime, and reported as not expressible as Validation Expressions |

One set of expressions is vendored as a fixture: `tests/fixtures/rcp-19/tests.txt`, the test file that accompanies the ratified grammar in `RESOStandards/transport`. Its format is described in [`tests/fixtures/rcp-19/README.md`](tests/fixtures/rcp-19/README.md).

## Notices

[`NOTICE`](NOTICE) lists the material from other projects: the CEL grammar from `google/cel-go` under Apache-2.0, and the ratified RCP-19 grammar and test file from `RESOStandards/transport` under the RESO EULA.
