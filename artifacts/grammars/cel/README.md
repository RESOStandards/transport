# Validation Expressions and CEL: Proof of Concept

This folder holds the proof of concept for [Transport #276](https://github.com/RESOStandards/transport/issues/276) and the evidence behind a proposal to move RESO business rules from Validation Expressions ([RCP-19](https://transport.reso.org/proposals/validation-expressions/)) to the [Common Expression Language](https://cel.dev/) (CEL). The proposal has no RCP number yet. It would supersede RCP-19, so its artifacts sit here, beside [RCP-19's](../rcp-19/), while it is discussed. Nothing here changes the ratified RCP-19 specification or its grammar; that is the Transport Workgroup's decision.

## What Is Here

| Folder | What it holds |
| :--- | :--- |
| [`transpiler/`](transpiler/) | A parser for Validation Expressions and a two-way transpiler between Validation Expressions and CEL, in TypeScript. It carries the ratified RCP-19 grammar, a corrected copy, the [list of deviations](transpiler/grammar/DEVIATIONS.md) between them and the [mapping](transpiler/doc/MAPPING.md) between the two languages. |

## The Proposal

Adopt CEL as the expression language for RESO validation and business rules in the next major version of RCP-19. Rules written as Validation Expressions keep working: RESO publishes a translator from Validation Expressions to CEL, so a rule written today runs on a CEL runtime.

## Why CEL

**Fixing Validation Expressions means breaking changes anyway.** A parser generated from the ratified grammar parses 45 of the 487 expressions in RCP-19's own test file, [`tests.txt`](https://github.com/RESOStandards/transport/blob/main/artifacts/grammars/rcp-19/tests.txt). A corrected grammar parses all 487, and the [deviations](transpiler/grammar/DEVIATIONS.md) list each correction with an input for it. Among them is an ambiguity inherited from RETS: `(x)` is both a grouped expression and a one-element list. Much of what the language means is not written down in today's specification either. Every one of these fixes changes the grammar or its meaning, which is a major version. If the change is breaking either way, it is better spent moving to an open language than patching this one.

**A bridge to an open, maintained language.** When Validation Expressions were adopted, existing implementations were expected to carry forward. Few did, so adopting them asks each implementer to build a parser and an interpreter from the grammar and the specification text. Where the specification is loose, implementations diverge: the most complete open-source implementation differs from RCP-19's own text in the places listed in the appendix. CEL has a published language definition, a conformance test suite and maintained runtimes in Go, Java, C++, TypeScript and Rust. It already validates configuration in Kubernetes admission policies and Google Cloud IAM conditions. The TypeScript and Rust runtimes run in web browsers as well as on servers, so one rule can be checked the same way wherever it is used.

**If CEL were ever abandoned, RESO could maintain it.** The language definition, its conformance tests and its runtimes are open source under the Apache 2.0 license. RESO could fork and maintain the parts it uses. That is the position RESO is in with Validation Expressions today, without a conformance suite or maintained runtimes.

**Nested and expanded data.** The Data Dictionary has expansions such as Media and Rooms, and providers send them inline. Validation Expressions cannot reach into them; adding that needs new grammar or new functions that existing parsers would not understand. CEL has field selection and list macros built in, for example `Media.exists(m, m.ImageOf == 'Front of Structure')`.

## What the Proof of Concept Shows So Far

### The Transpiler

- Every expression the corrected grammar parses has a CEL form, and that CEL reads back into the same syntax tree. All 416 distinct expressions in `tests.txt` make the round trip, as do 2,000 generated syntax trees that cover every kind of node and every operator. So do all 302 checks in Zenlist's public RCP-19 compliance tests (see the appendix).
- CEL that a Validation Expression cannot say, such as selecting a field of an expanded record, is reported with its position rather than guessed at.
- The [mapping](transpiler/doc/MAPPING.md) lists every rule between the two languages, including how the `(x)` ambiguity is resolved, and the evaluation questions the mapping does not settle.
- 1,229 tests, run with `npm test`.

### Rules Over Expanded Data, Evaluated in CEL

The tests evaluate rules over a Property record served with `$expand=Media,Rooms`, using Data Dictionary field names, lookup values and types, on [`@bufbuild/cel`](https://github.com/bufbuild/cel-es), a CEL runtime that runs in browsers and on servers ([`tests/expanded-data.test.ts`](transpiler/tests/expanded-data.test.ts)):

| Rule | CEL |
| :--- | :--- |
| The expanded photos match the flattened PhotosCount | `size(Media.filter(m, m.MediaCategory == 'Photo')) == PhotosCount` |
| There is a photo of the front of the structure | `Media.exists(m, m.MediaCategory == 'Photo' && m.ImageOf == 'Front of Structure')` |
| The bedrooms among the expanded Rooms match BedroomsTotal | `size(Rooms.filter(r, r.RoomType == 'Bedroom')) == BedroomsTotal` |
| Every room area that is given is positive | `Rooms.all(r, !has(r.RoomArea) \|\| r.RoomArea > 0.0)` |
| Every media record has an Order | `Media.all(m, has(m.Order))` |

Each rule holds on a consistent listing and fails on an inconsistent one: three photos with a PhotosCount of 5, or a PhotosCount of 4 when the fourth media record is a floor plan, not a photo. None of these rules can be written as a Validation Expression, and the transpiler reports each one as not expressible.

Two findings for a RESO CEL environment, on this runtime as on Google's: equality works across numeric types, so the integer `size()` compares with the Decimal PhotosCount, but arithmetic does not, so `PhotosCount * 2` is an error where `PhotosCount * 2.0` is 6; and a field the record does not carry is an error rather than empty, so the environment has to bind every field it declares.

### What a CEL Environment for RESO Needs

- **Types from the Data Dictionary.** CEL does not mix integers and decimals: `ListPrice * 2` fails when `ListPrice` is a decimal and `2` an integer. A translator has to take each field's type from RESO's reference metadata and write literals of the right type.
- **Declared RESO variables and functions.** `LAST` (the previous version of a record), member and office context, and the current date and time are not part of CEL. RESO would declare them as a named CEL environment, so every runtime offers the same ones.

## What Comes Next

1. **Evaluate rules both ways.** Each rule in `tests.txt`, over generated records typed from the Data Dictionary, evaluated as a Validation Expression by a reference implementation and as its CEL translation by CEL runtimes that run in browsers and on servers (TypeScript, already used above, and Rust), with the results compared and each runtime's speed and size reported.
2. **Settle the evaluation questions** the mapping lists, against the original 2022 RCP-19 text, which defined more of the language than today's document does.
3. **Propose RESO's CEL environment:** the names, types and functions every runtime offers.

## If the Workgroup Adopts CEL

This folder becomes the artifacts of the new specification, which would supersede RCP-19: the corrected Validation Expression grammar, the CEL grammar, the mapping and the transpiler. Together they are the bridge for anyone with Validation Expressions today: translate the rules to CEL with RESO's tool and check the result. The transpiler would also become part of RESO's open-source SDK.

## Running It

The transpiler needs Node.js 22 or later:

```sh
cd transpiler
npm install
npm test
```

## Appendix: Other Implementations

The proof of concept compared Validation Expressions against [`rets_expression`](https://github.com/zenlist/rets_expression) 0.2.3 by Zenlist, the most complete open-source implementation of Validation Expressions available, published under the MIT license. Nothing from it is included in this folder. Zenlist also publishes [RCP-19 compliance tests](https://github.com/zenlist/reso-rcp19-compliance-tests), which RCP-19 credits. All 302 of their checks parse and make the round trip through the transpiler. They are not included here either, but [`tests/compliance-tests.test.ts`](transpiler/tests/compliance-tests.test.ts) runs against a checkout of them; without one, it is skipped. To check it yourself:

```sh
git clone https://github.com/zenlist/reso-rcp19-compliance-tests /tmp/rcp19-compliance-tests
git -C /tmp/rcp19-compliance-tests checkout 06c00512f74a386fced78f56cef40b3184c7d6bf
cd transpiler
npm install
RCP19_COMPLIANCE_TESTS=/tmp/rcp19-compliance-tests/tests npx vitest run tests/compliance-tests.test.ts
```

It checks that the nine files hold 302 checks, that every check parses and that every check makes the round trip to CEL and back to the same syntax tree.

Measured against RCP-19 1.0.0's own text, `rets_expression` differs in these places:

- the collection functions' argument counts: `UNION` and `INTERSECTION` accept fewer than two arguments and `DIFFERENCE` rejects more than two, where the specification says two or more;
- date literals: `#2023-12-04#`, the specification's own example, does not parse;
- signed numbers: `-2` does not parse, where the grammar allows a sign;
- special values: `.MEMBER_MLS_SECURITY_CLASS.` and the other context values do not parse, so the specification's own grouping examples cannot run.

These are notes on a loose specification more than on an implementation: where RCP-19 says nothing, behavior is observed, not specified, and no implementation can be called wrong. They show why the move proposed here rests on a language with a published definition and a conformance suite.
