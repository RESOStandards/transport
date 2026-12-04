# Deviations from the Ratified RCP-19 Grammar

This folder holds two Validation Expression grammars:

- `ValidationExpression.ratified.g4` is the ratified RCP-19 grammar, copied unchanged from [`RESOStandards/transport`](https://github.com/RESOStandards/transport/blob/main/artifacts/grammars/rcp-19/ValidationExpression.g4) at commit `6c94f12516c3ebae9a569f74e063a698d40ee2f7`. It is the standard.
- `ValidationExpression.g4` is a corrected copy. The parser in this package is generated from it.

The ratified grammar in transport is not changed by this package. Correcting it is a decision for the RESO Transport Workgroup, and this document is the list of what such a correction would cover.

## Why a Corrected Copy Is Needed

A parser generated from the ratified grammar rejects most of the expressions that RCP-19 and its own test file contain. Of the 487 expressions in [`tests.txt`](https://github.com/RESOStandards/transport/blob/main/artifacts/grammars/rcp-19/tests.txt), the ratified grammar parses 45 and the corrected grammar parses 487.

## How the Outcomes Were Measured

Each input in the table was given to a parser generated from each grammar by `antlr-ng` 1.0.10. The ratified parser starts at its top rule `exp`, and the corrected parser at `expression`. The outcomes are:

| Outcome | Meaning |
|---|---|
| Parses | No syntax error, and the whole input is read |
| Parses, ambiguous | As above, and the parser reports that the input has two derivations |
| Stops early | No syntax error, but the parser stops before the end of the input and leaves the rest unread |
| Syntax error | The lexer or the parser reports an error |

The test suite reads the table below and checks every row against both generated parsers, so the table cannot drift from the grammars.

## Deviations

"Specification" means [RCP-19 version 1.0.0](https://github.com/RESOStandards/transport/blob/main/proposals/validation-expressions.md), "ratified grammar" means `ValidationExpression.ratified.g4` and "test file" means `tests.txt`. A pipe character in the Input column is escaped as `\|`.

| # | Change | Input | Ratified | Corrected | Follows |
|---|---|---|---|---|---|
| 1 | A new entry rule, `expression : exp EOF`, requires the end of input. The ratified grammar has no such rule, so its parser accepts a valid prefix and leaves the rest unread. | `3+5)` | Stops early | Syntax error | Specification, Section 2.2: a `RuleExpression` is "the Validation Expression using the grammar", one whole expression |
| 2 | `funcExp` is an alternative of `atomExp`, so a function call can be an operand. In the ratified grammar it is only an alternative of the top rule `exp`. | `foo()+1` | Stops early | Parses | Test file, line 16: `IIF(ParkingTotal != .EMPTY., ParkingTotal, 0) = IIF(GarageSpaces != .EMPTY., GarageSpaces, 0) + ...` |
| 3 | `collectionExp` is an alternative of `atomExp`, so `LIST(...)` and `SET(...)` can be operands. | `1.IN.SET(1,2)` | Syntax error | Parses | Test file, line 7: `.NOT. MlsStatus .IN. SET(...)` |
| 4 | `specValue` is `DOT specOp DOT`, where the new parser rule `specOp` lists the reserved words of the ratified `SPECOP` token. The ratified rule is `DOT FIELD_NAME DOT`, which no special value can match. | `.TRUE.` | Syntax error | Parses | Specification, Section 2.1.2: `.MEMBER_MLS_SECURITY_CLASS. != 'Admin'`. Test file, line 3: `.TRUE.` |
| 5 | The composite tokens `RESO_SPECIAL_TOKENS`, `SPECFUNC` and `SPECOP` are removed. `RESO_SPECIAL_TOKENS` is declared before `FIELD_NAME` and matches the same text, so no field name ever reaches the parser as `FIELD_NAME`. | `ListPrice` | Syntax error | Parses | Specification, Section 2.1.2: "To get current value of any field, use the Data Dictionary name: `ListPrice`" |
| 6 | `func` names the `IIF` and `MATCH` tokens directly. In the ratified lexer `IIF` and `MATCH` are declared before `SPECFUNC`, so `SPECFUNC` is never produced. | `IIF(1,2,3)` | Syntax error | Parses | Specification, Section 2.2: `IIF(LAST StandardStatus != 'Closed' .AND. StandardStatus = 'Closed', #2023-12-04#, NULL)` |
| 7 | A field name is any name that starts with a letter and continues with letters and digits (token `ALPHANUM`). The ratified `FIELD_NAME` is a list of five names marked `TODO`. | `MlsStatus` | Syntax error | Parses | Ratified grammar, line 188: "TODO: Dynamically fill in your FIELD_NAMEs here". Test file, line 2: `MlsStatus = "Closed"` |
| 8 | A field name can also contain underscores after its first letter (token `FIELD_NAME`). Function names stay `ALPHANUM`, without underscores, as ratified. | `ZL_X` | Syntax error | Parses | Test file, line 1: `ZL_ExpirationReminderSentTimestamp` |
| 9 | `ALPHA` and `DIGIT` are fragments. As tokens declared before `ALPHANUM`, they take every one-letter name. | `T` | Syntax error | Parses | Test file, line 263: `T .AND. F` |
| 10 | An integer is one token, `INTEGER`. The ratified `intValue` is `DIGIT+` in the parser, and the `YEAR`, `MONTH` and `DAY` tokens take most numbers of two or four digits before the parser sees them. | `10` | Syntax error | Parses | Test file, line 13: `ListPrice >= 10000000` |
| 11 | `YEAR`, `MONTH` and `DAY` are fragments used only inside dates and timestamps. | `2023` | Syntax error | Parses | Test file, line 13, as above |
| 12 | A decimal is one token, `DECIMAL`. | `5.01` | Syntax error | Parses | Specification, Section 2.1.2: `ListPrice > 5.01` |
| 13 | Because a number is one token, white space cannot split it. The ratified parser rule reads two digits separated by spaces as one integer, 42. | `4  2` | Parses | Syntax error | Specification, Section 2.1.2: every number in the examples is written without spaces |
| 14 | `timeValue` is `ISO_TIMESTAMP` or `ISO_DATE`. The ratified rule wraps `HASH` around `ISO_TIMESTAMP`, which already includes both hashes, and never uses `ISO_DATE`. | `#2023-12-04#` | Syntax error | Parses | Specification, Section 2.2: `#2023-12-04#` |
| 15 | The parts of a timestamp are ranges: month `00` to `12`, hour `00` to `23`, minute and second `00` to `59`. In the ratified lexer `[0-12]`, `[0-23]` and `[0-59]` are character classes that match one character each. | `#2023-12-04T06:12:24.00Z#` | Syntax error | Parses | Ratified grammar, line 219: `#2023-12-04T06:12:24.00Z#` |
| 16 | The hour of a time zone offset is `0` to `12`, written with one or two digits. | `#2023-12-04T06:12:24.00-7:00#` | Syntax error | Parses | Ratified grammar, line 219: `#2023-12-04T06:12:24.00-7:00#` |
| 17 | The `SINGLE_SPACE` token is removed. It is declared before `WS` and matches one space, so in the ratified lexer a single space between two tokens is a token of its own, which no parser rule accepts. | `3 + 5` | Stops early | Parses | Specification, Section 2.1.2: `3 + 5` |
| 18 | `CONCAT` is one pipe or two. The ratified token is one pipe, and the unused `PIPE` token is removed. | `'a'\|\|'b'` | Syntax error | Parses | Test file, line 247: `Greeting \|\| Subject` |
| 19 | A quoted term can contain a backslash, written as two backslashes. The ratified `QUOTED_TERM` excludes the backslash entirely. | `'a\\b'` | Syntax error | Parses | Test file, line 485: `MATCH(String, 'is\\s+the')` |
| 20 | A double-quoted term can contain a double quote, written as a backslash and a quote. | `"a\"b"` | Syntax error | Parses | Test file, line 221: `(?:\".*?\"\|'.*?'\|[^'\">\\s]+)` inside a double-quoted term |
| 21 | The arguments of `UNION`, `INTERSECTION` and `DIFFERENCE` are expressions. The ratified rule takes only `collectionExp`, so a function that returns a collection cannot be an argument. | `UNION(foo(),LIST(2))` | Syntax error | Parses | Test file, line 384: `UNION(IIF(SingleCategory = 'One', SET('One A', 'One B'), SET()), ...)` |
| 22 | `list` has no items or at least two. One parenthesized expression is grouping and nothing else. In the ratified grammar `(x)` matches both `LPAREN exp RPAREN` and `list`. | `(1)` | Parses, ambiguous | Parses | Ratified grammar, lines 64 and 65: "original VE writing had that all lists of size 1 were atomExp, not list. LIST() and SET() were created instead ... and should be used instead." |

## The One-Item List

Row 22 is the ambiguity that the grammar inherited from RETS 1.9. The corrected grammar resolves it in the syntax, and the transpiler adds one rule so that the old way of writing a one-item list keeps its meaning:

- `(x)` is grouping.
- `()` and `(x, y)` are lists. `LIST(...)` and `SET(...)` are collections of any size, including one.
- A literal value on the list side of `.IN.` or `.CONTAINS.` counts as a list of one item, as RETS 1.9 read it. `Status .IN. ('Active')` therefore means the same as `Status .IN. LIST('Active')`.

The third point is applied by the transpiler when it reads the parse tree. It is described in [`doc/MAPPING.md`](../doc/MAPPING.md).

## Kept as Ratified

These points were noticed and deliberately left alone, because changing them would add to the language or pick between two readings. Each is a question for the Transport Workgroup.

| Point | Ratified Grammar | Why It Is Noted |
|---|---|---|
| `NULL` | The `NULL` token is declared and no parser rule uses it, so `NULL` is a reserved word and not a value. | The specification's Section 2.2 example ends with `NULL`, and does not parse for that reason alone. |
| `.any.` | The token is declared as the lowercase `'any'`. Every other special value is uppercase. | `.ANY.` does not parse. |
| Fraction of a second | A timestamp requires the dot after the seconds, with or without digits after it. | `#2023-12-04T06:12:24Z#` does not parse, and `#2023-12-04T06:12:24.Z#` does. |
| Word operators | The comparison operators are symbols only. | The specification's Section 2.2 response example uses `ListPrice GT LAST ListPrice * 2`. |
| Escapes | Only the two escapes in rows 19 and 20 are added. | A single-quoted term cannot contain a single quote, and any other backslash sequence is a syntax error. |
| Sign | A sign is part of a number. | `-ListPrice` does not parse. |
| Function names | Letters and digits only. | `foo_bar()` does not parse. |
| Empty comment | A comment needs at least one character. | `/**/` does not parse. |
