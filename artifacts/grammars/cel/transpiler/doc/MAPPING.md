# Validation Expressions and CEL

This document lists every construct of the RESO Validation Expression language ([RCP-19](https://github.com/RESOStandards/transport/blob/main/proposals/validation-expressions.md)) with its form in the [Common Expression Language](https://github.com/google/cel-spec/blob/master/doc/langdef.md) (CEL), and the reverse.

The Validation Expression side is the corrected grammar in [`grammar/ValidationExpression.g4`](../grammar/ValidationExpression.g4). [`grammar/DEVIATIONS.md`](../grammar/DEVIATIONS.md) lists how it differs from the ratified grammar. The CEL side is the grammar in [`grammar/CEL.g4`](../grammar/CEL.g4).

## How the Mapping Works

Both languages are read into one syntax tree, and both are written from it. `veToCel` reads a Validation Expression and writes CEL. `celToVe` reads CEL and writes a Validation Expression.

The mapping is total in both directions:

- Every expression the corrected grammar parses has a CEL form. `veToCel` fails only on a syntax error.
- Every CEL expression that `veToCel` can write, and every use of the environment below that a Validation Expression can say, has a Validation Expression form. `celToVe` reads it back into the same tree.
- Any other CEL is valid CEL that a Validation Expression cannot say. `celToVe` returns a "not expressible as a Validation Expression" error for each such construct, with its position. [CEL with No Validation Expression Form](#cel-with-no-validation-expression-form) lists them.

Three rules decide the CEL form of a construct:

1. Where CEL has the construct, the CEL form is used: the logical, comparison and arithmetic operators, `in`, list literals, the conditional operator, strings, numbers, `true`, `false` and `timestamp()`.
2. Where CEL does not have it, the construct is written with a name that the CEL environment declares. A reserved word of the Validation Expression grammar keeps its spelling: `.TODAY.` is the variable `TODAY`, `SET(1, 2)` is the function `SET([1, 2])`, and `LAST ListPrice` is `LAST.ListPrice`, a field of the variable `LAST`. RCP-19 says that functions "MUST NOT use any FIELD_NAMEs or reserved words". That rule is about the function names of a Validation Expression, and says nothing about CEL. The corrected grammar adds the other half: its lexer reads a reserved word before any name, so a reserved word is never a field name either. This package concludes from the two that a reserved-word spelling is free to use as an environment name. The two operators without a CEL operator, `.CONTAINS.` and concatenation, are receiver-style calls, a form no Validation Expression construct maps to.
3. Where a Validation Expression field or function has a name that CEL already uses, the name gets a leading underscore. [Names That CEL Already Uses](#names-that-cel-already-uses) has the list.

The tree keeps meaning and drops spelling. The last column of each table shows what `celToVe` writes for the CEL in the middle column. It is the same expression as the first column, in one fixed spelling. [Spelling That Is Not Kept](#spelling-that-is-not-kept) lists the differences.

The test suite reads the tables in this document and checks every row in both directions, so the tables cannot drift from the code. A pipe character in a table cell is escaped as `\|`.

## Operators

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `A .OR. B` | `A \|\| B` | `A .OR. B` |
| `A .AND. B` | `A && B` | `A .AND. B` |
| `.NOT. A` | `!A` | `.NOT. A` |
| `A = B` | `A == B` | `A = B` |
| `A != B` | `A != B` | `A != B` |
| `A < B` | `A < B` | `A < B` |
| `A <= B` | `A <= B` | `A <= B` |
| `A > B` | `A > B` | `A > B` |
| `A >= B` | `A >= B` | `A >= B` |
| `A .CONTAINS. B` | `A.contains(B)` | `A .CONTAINS. B` |
| `A .IN. B` | `A in B` | `A .IN. B` |
| `A + B` | `A + B` | `A + B` |
| `A - B` | `A - B` | `A - B` |
| `A * B` | `A * B` | `A * B` |
| `A / B` | `A / B` | `A / B` |
| `A .MOD. B` | `A % B` | `A .MOD. B` |
| `A \| B` | `A.concat(B)` | `A \| B` |
| `A \|\| B` | `A.concat(B)` | `A \| B` |

Concatenation is not written as the CEL `+`. A Validation Expression tells `A + B` from `A | B`, and one CEL operator for both would lose the difference on the way back.

## Precedence and Parentheses

The two languages rank their operators differently. In a Validation Expression `.NOT.` binds more loosely than a comparison, and `=`, `<` and `.IN.` are three separate levels that each take two operands. In CEL `!` binds more tightly than any binary operator, and `==`, `<` and `in` are one level that associates to the left. Each direction adds the parentheses the target language needs and drops the ones it does not.

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `.NOT. A = B` | `!(A == B)` | `.NOT. A = B` |
| `(.NOT. A) = B` | `!A == B` | `(.NOT. A) = B` |
| `.NOT. .NOT. A` | `!!A` | `.NOT. .NOT. A` |
| `A = (B < C)` | `A == (B < C)` | `A = B < C` |
| `(A = B) < C` | `A == B < C` | `(A = B) < C` |
| `A .IN. B = C` | `A in B == C` | `A .IN. B = C` |
| `A .IN. (B = C)` | `A in (B == C)` | `A .IN. (B = C)` |
| `A .OR. B .AND. C` | `A \|\| B && C` | `A .OR. B .AND. C` |
| `(A .OR. B) .AND. C` | `(A \|\| B) && C` | `(A .OR. B) .AND. C` |
| `A - (B - C)` | `A - (B - C)` | `A - (B - C)` |
| `(A + B) * C` | `(A + B) * C` | `(A + B) * C` |
| `A + B \| C` | `(A + B).concat(C)` | `A + B \| C` |
| `A * -1` | `A * -1` | `A * -1` |
| `IIF(A, IIF(B, 1, 2), 3)` | `A ? (B ? 1 : 2) : 3` | `IIF(A, IIF(B, 1, 2), 3)` |
| `IIF(A, 1, IIF(B, 2, 3))` | `A ? 1 : B ? 2 : 3` | `IIF(A, 1, IIF(B, 2, 3))` |

## Literals

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `'abc'` | `'abc'` | `'abc'` |
| `"abc"` | `'abc'` | `'abc'` |
| `''` | `''` | `''` |
| `"it's"` | `"it's"` | `"it's"` |
| `"say \"hi\""` | `'say "hi"'` | `'say "hi"'` |
| `'is\\s+the'` | `'is\\s+the'` | `'is\\s+the'` |
| `42` | `42` | `42` |
| `-42` | `-42` | `-42` |
| `+42` | `42` | `42` |
| `3.14159` | `3.14159` | `3.14159` |
| `-3.5` | `-3.5` | `-3.5` |
| `#2023-12-04#` | `ISO_DATE('2023-12-04')` | `#2023-12-04#` |
| `#2023-12-04T06:12:24.00Z#` | `timestamp('2023-12-04T06:12:24.00Z')` | `#2023-12-04T06:12:24.00Z#` |
| `#2023-12-04T06:12:24.00-7:00#` | `timestamp('2023-12-04T06:12:24.00-07:00')` | `#2023-12-04T06:12:24.00-07:00#` |
| `#2023-12-04T06:12:24.Z#` | `timestamp('2023-12-04T06:12:24Z')` | `#2023-12-04T06:12:24.Z#` |

Notes on the literals:

- A string keeps its text. In both languages two backslashes are one backslash, so the regular expression in `'is\\s+the'` is `is\s+the` on both sides. A line break inside a quoted term is written as `\n` or `\r` in CEL, which does not allow a raw line break in a string.
- A number keeps its digits as written. Integers and decimals are kept as text, so no precision is lost.
- A date has no CEL type. It is the environment function `ISO_DATE`, named after the grammar's token, with the date as a string.
- A timestamp is the CEL standard function `timestamp`, which reads an RFC 3339 string. The grammar lets the hour of an offset have one digit and requires the dot after the seconds. RFC 3339 needs two digits and has no dot without digits, so `veToCel` writes the RFC 3339 form and `celToVe` writes the dot back.

## Special Values

`.TRUE.` and `.FALSE.` are the CEL literals. Every other special value is a CEL variable with the spelling of its reserved word.

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `.TRUE.` | `true` | `.TRUE.` |
| `.FALSE.` | `false` | `.FALSE.` |
| `.EMPTY.` | `EMPTY` | `.EMPTY.` |
| `.TODAY.` | `TODAY` | `.TODAY.` |
| `.NOW.` | `NOW` | `.NOW.` |
| `.ENTRY.` | `ENTRY` | `.ENTRY.` |
| `.OLDVALUE.` | `OLDVALUE` | `.OLDVALUE.` |
| `.UPDATEACTION.` | `UPDATEACTION` | `.UPDATEACTION.` |
| `.any.` | `any` | `.any.` |
| `.MEMBER_LOGIN_ID.` | `MEMBER_LOGIN_ID` | `.MEMBER_LOGIN_ID.` |
| `.MEMBER_MLS_SECURITY_CLASS.` | `MEMBER_MLS_SECURITY_CLASS` | `.MEMBER_MLS_SECURITY_CLASS.` |
| `.MEMBER_TYPE.` | `MEMBER_TYPE` | `.MEMBER_TYPE.` |
| `.MEMBER_MLS_ID.` | `MEMBER_MLS_ID` | `.MEMBER_MLS_ID.` |
| `.OFFICE_BROKER_MLS_ID.` | `OFFICE_BROKER_MLS_ID` | `.OFFICE_BROKER_MLS_ID.` |
| `.OFFICE_MLS_ID.` | `OFFICE_MLS_ID` | `.OFFICE_MLS_ID.` |

The ratified grammar declares `any` in lowercase, so the value is written `.any.` here, and `.ANY.` is a syntax error. `.EMPTY.` is its own variable and is not the CEL `null`: the mapping does not decide whether the two mean the same.

## Fields

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `ListPrice` | `ListPrice` | `ListPrice` |
| `[ListPrice]` | `ListPrice` | `ListPrice` |
| `LAST ListPrice` | `LAST.ListPrice` | `LAST ListPrice` |
| `[LAST ListPrice]` | `LAST.ListPrice` | `LAST ListPrice` |
| `ZL_ExpirationReminderSentTimestamp` | `ZL_ExpirationReminderSentTimestamp` | `ZL_ExpirationReminderSentTimestamp` |
| `ListPrice != LAST ListPrice` | `ListPrice != LAST.ListPrice` | `ListPrice != LAST ListPrice` |

A field is a CEL variable of the same name. The brackets are a second spelling of the same field, which RCP-19 keeps "for backwards compatibility with RETS".

`LAST ListPrice` is a field selection on the variable `LAST`, which holds the record as it was before the change. It is not written as a function, `LAST(ListPrice)`, because a CEL function receives the value of its argument and not its name: the function would be handed the current price and could not know which field to look up.

## Functions

`IIF` with three arguments is the CEL conditional operator, which evaluates only the branch it selects. Every other function call keeps its name and its arguments, and the CEL environment declares the function.

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `IIF(A, B, C)` | `A ? B : C` | `IIF(A, B, C)` |
| `IIF(A, B)` | `IIF(A, B)` | `IIF(A, B)` |
| `MATCH(PublicRemarks, '^This')` | `MATCH(PublicRemarks, '^This')` | `MATCH(PublicRemarks, '^This')` |
| `foo()` | `foo()` | `foo()` |
| `foo('bar', 'baz', 42)` | `foo('bar', 'baz', 42)` | `foo('bar', 'baz', 42)` |
| `BOOL('YES')` | `BOOL('YES')` | `BOOL('YES')` |
| `CHAR(1)` | `CHAR(1)` | `CHAR(1)` |
| `CHARF(1.1, 1)` | `CHARF(1.1, 1)` | `CHARF(1.1, 1)` |
| `INT('7')` | `INT('7')` | `INT('7')` |
| `FLOAT('7.32')` | `FLOAT('7.32')` | `FLOAT('7.32')` |
| `DATE('2023-04-21')` | `DATE('2023-04-21')` | `DATE('2023-04-21')` |
| `TIME('2023-04-21T01:02:03Z')` | `TIME('2023-04-21T01:02:03Z')` | `TIME('2023-04-21T01:02:03Z')` |
| `SUBSTR('Example', 1, 4)` | `SUBSTR('Example', 1, 4)` | `SUBSTR('Example', 1, 4)` |
| `STRLEN('Example')` | `STRLEN('Example')` | `STRLEN('Example')` |
| `LOWER('Example')` | `LOWER('Example')` | `LOWER('Example')` |
| `UPPER('Example')` | `UPPER('Example')` | `UPPER('Example')` |
| `YEAR(CloseDate)` | `YEAR(CloseDate)` | `YEAR(CloseDate)` |
| `MONTH(CloseDate)` | `MONTH(CloseDate)` | `MONTH(CloseDate)` |
| `DAY(CloseDate)` | `DAY(CloseDate)` | `DAY(CloseDate)` |
| `WEEKDAY(CloseDate)` | `WEEKDAY(CloseDate)` | `WEEKDAY(CloseDate)` |
| `TYPEOF(1.1)` | `TYPEOF(1.1)` | `TYPEOF(1.1)` |
| `LENGTH(Appliances)` | `LENGTH(Appliances)` | `LENGTH(Appliances)` |

Notes on the functions:

- The grammar lets `IIF` take any number of arguments. With any number other than three it stays a call to `IIF`.
- `MATCH` stays a function. CEL has `matches`, which follows the RE2 syntax, but RCP-19 does not say which regular expression syntax `MATCH` follows, so the mapping does not equate them.
- The grammar names only `IIF` and `MATCH`. `BOOL` through `LENGTH` are the functions the RCP-19 test file uses. They are ordinary function names to the grammar, and they are listed here because the CEL environment has to declare each one that an expression uses.
- `DATE('2023-04-21')` is a call to the function `DATE`, and `#2023-04-21#` is a date literal. They are different expressions and stay different in CEL: `DATE('2023-04-21')` and `ISO_DATE('2023-04-21')`.

## Collections

A list is a CEL list. A set, and each collection operator, is an environment function with one argument, a list of its items. CEL functions take a fixed number of arguments, and these take any number.

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `LIST(1, 2, 2, 3)` | `[1, 2, 2, 3]` | `LIST(1, 2, 2, 3)` |
| `LIST()` | `[]` | `LIST()` |
| `(1, 2, 3)` | `[1, 2, 3]` | `LIST(1, 2, 3)` |
| `()` | `[]` | `LIST()` |
| `(ListPrice, Status, 3+5, LAST Status, (1, 2, 3))` | `[ListPrice, Status, 3 + 5, LAST.Status, [1, 2, 3]]` | `LIST(ListPrice, Status, 3 + 5, LAST Status, LIST(1, 2, 3))` |
| `SET(1, 2, 2, 3)` | `SET([1, 2, 2, 3])` | `SET(1, 2, 2, 3)` |
| `SET()` | `SET([])` | `SET()` |
| `UNION(LIST(1, 2), SET(3))` | `UNION([[1, 2], SET([3])])` | `UNION(LIST(1, 2), SET(3))` |
| `INTERSECTION(SET(DIFFERENCE(LIST(1, 2, 3), SET(1))), SET(2))` | `INTERSECTION([SET([DIFFERENCE([[1, 2, 3], SET([1])])]), SET([2])])` | `INTERSECTION(SET(DIFFERENCE(LIST(1, 2, 3), SET(1))), SET(2))` |
| `DIFFERENCE(LIST(1, 2, 3), LIST(1, 2))` | `DIFFERENCE([[1, 2, 3], [1, 2]])` | `DIFFERENCE(LIST(1, 2, 3), LIST(1, 2))` |
| `UNION()` | `UNION([])` | `UNION()` |
| `UNION(IIF(A, SET(1), SET()), SET(2))` | `UNION([A ? SET([1]) : SET([]), SET([2])])` | `UNION(IIF(A, SET(1), SET()), SET(2))` |

## The One-Item List

In the ratified grammar `(x)` is both a parenthesized expression and a list of one item. One rule makes the mapping total:

- From a Validation Expression to CEL, one parenthesized item is grouping. No items, or two or more, is a list. `LIST(...)` and `SET(...)` are collections of any size. A literal on the list side of `.IN.` or `.CONTAINS.` counts as a list of one item, as RETS 1.9 read it.
- From CEL to a Validation Expression, a list is always written `LIST(...)`. A list of one item is never written `(y)`.

The list side is the right operand of `.IN.` and the left operand of `.CONTAINS.`. A literal is a string, a number, a date, a timestamp, `.TRUE.` or `.FALSE.`.

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `(x)` | `x` | `x` |
| `('A')` | `'A'` | `'A'` |
| `LIST(x)` | `[x]` | `LIST(x)` |
| `Status .IN. ('Active')` | `Status in ['Active']` | `Status .IN. LIST('Active')` |
| `Status .IN. 'Active'` | `Status in ['Active']` | `Status .IN. LIST('Active')` |
| `Status .IN. LIST('Active')` | `Status in ['Active']` | `Status .IN. LIST('Active')` |
| `Status .IN. ('Active', 'Pending')` | `Status in ['Active', 'Pending']` | `Status .IN. LIST('Active', 'Pending')` |
| `('Active') .CONTAINS. Status` | `['Active'].contains(Status)` | `LIST('Active') .CONTAINS. Status` |
| `Bedrooms .IN. (3)` | `Bedrooms in [3]` | `Bedrooms .IN. LIST(3)` |
| `Status .IN. (AllowedStatuses)` | `Status in AllowedStatuses` | `Status .IN. AllowedStatuses` |
| `propertySubtypes .CONTAINS. 'OTHR'` | `propertySubtypes.contains('OTHR')` | `propertySubtypes .CONTAINS. 'OTHR'` |

The last two rows show the limit of the rule. A field, a function call or a computed value on the list side is left as written, because nothing in the expression says whether it holds one value or a list. Only a literal is known to be a single value when the expression is read.

In the other direction:

| CEL | Validation Expression | Back to CEL |
|---|---|---|
| `[y]` | `LIST(y)` | `[y]` |
| `x in [y]` | `x .IN. LIST(y)` | `x in [y]` |
| `[]` | `LIST()` | `[]` |
| `[1, 2]` | `LIST(1, 2)` | `[1, 2]` |

## Names That CEL Already Uses

A Validation Expression field or function can have a name that CEL reserves or declares. Such a name is written in CEL with a leading underscore. No Validation Expression name starts with an underscore, so the escaped name cannot collide with another field or function.

| Validation Expression | CEL | Back to Validation Expression |
|---|---|---|
| `in` | `_in` | `in` |
| `type = 'A'` | `_type == 'A'` | `type = 'A'` |
| `LAST string` | `LAST._string` | `LAST string` |
| `size(x)` | `_size(x)` | `size(x)` |
| `timestamp('2023')` | `_timestamp('2023')` | `timestamp('2023')` |
| `has(function)` | `_has(_function)` | `has(function)` |
| `ISO_DATE` | `_ISO_DATE` | `ISO_DATE` |

The names are the ones the CEL language definition lists, and the one this mapping adds:

| Group | Names |
|---|---|
| CEL keywords | `false`, `in`, `null`, `true` |
| CEL reserved words | `as`, `break`, `const`, `continue`, `else`, `for`, `function`, `if`, `import`, `let`, `loop`, `package`, `namespace`, `return`, `var`, `void`, `while` |
| CEL macros | `has`, `all`, `exists`, `exists_one`, `filter`, `map` |
| CEL standard functions | `size`, `contains`, `endsWith`, `matches`, `startsWith`, `getDate`, `getDayOfMonth`, `getDayOfWeek`, `getDayOfYear`, `getFullYear`, `getHours`, `getMilliseconds`, `getMinutes`, `getMonth`, `getSeconds` |
| CEL standard types and conversions | `bool`, `bytes`, `double`, `duration`, `dyn`, `int`, `list`, `map`, `null_type`, `string`, `timestamp`, `type`, `uint` |
| Declared by this mapping | `ISO_DATE` |

## Spelling That Is Not Kept

`veToCel` followed by `celToVe` returns the same expression, in one fixed spelling. These differences in spelling are not kept:

| Written | Returned | Why |
|---|---|---|
| `(x)` | `x` | Grouping parentheses are added back only where the grammar needs them |
| `[ListPrice]` | `ListPrice` | The brackets are a second spelling of the same field |
| `(1, 2)` | `LIST(1, 2)` | The grammar's comment says `LIST()` "should be used instead" |
| `Status .IN. ('Active')` | `Status .IN. LIST('Active')` | The one-item list is written in the unambiguous form |
| `"abc"` | `'abc'` | A string is written with single quotes unless it contains one |
| `+42` | `42` | A plus sign on a number changes nothing |
| `A \|\| B` | `A \| B` | One pipe is the ratified spelling of concatenation |
| `#2023-12-04T06:12:24.00-7:00#` | `#2023-12-04T06:12:24.00-07:00#` | The offset hour is written with two digits |
| `1 /* note */ + 2` | `1 + 2` | Comments are not part of the expression |

## Environment

A standard CEL environment has no field values, no special values and none of the functions below. The CEL side declares them. The spelling is fixed by this mapping, and the meaning of each is the meaning RCP-19 gives the construct it stands for.

### Variables

| CEL Variable | Stands For |
|---|---|
| A field name, such as `ListPrice` | The current value of the field |
| `LAST` | The record before the change. `LAST.ListPrice` is `LAST ListPrice`, the last value of the field. |
| `EMPTY` | `.EMPTY.` |
| `TODAY` | `.TODAY.` |
| `NOW` | `.NOW.` |
| `ENTRY` | `.ENTRY.` |
| `OLDVALUE` | `.OLDVALUE.` |
| `UPDATEACTION` | `.UPDATEACTION.` |
| `any` | `.any.` |
| `MEMBER_LOGIN_ID` | `.MEMBER_LOGIN_ID.` |
| `MEMBER_MLS_SECURITY_CLASS` | `.MEMBER_MLS_SECURITY_CLASS.` |
| `MEMBER_TYPE` | `.MEMBER_TYPE.` |
| `MEMBER_MLS_ID` | `.MEMBER_MLS_ID.` |
| `OFFICE_BROKER_MLS_ID` | `.OFFICE_BROKER_MLS_ID.` |
| `OFFICE_MLS_ID` | `.OFFICE_MLS_ID.` |

### Functions

| CEL Function | Call Style | Stands For |
|---|---|---|
| `ISO_DATE(string)` | Global | A date literal, `#YYYY-MM-DD#` |
| `SET(list)` | Global | `SET(...)`, in which duplicate items are removed |
| `UNION(list)` | Global | `UNION(...)`. The list holds the collections. |
| `INTERSECTION(list)` | Global | `INTERSECTION(...)` |
| `DIFFERENCE(list)` | Global | `DIFFERENCE(...)` |
| `MATCH(...)` | Global | `MATCH(...)` |
| `IIF(...)` | Global | `IIF` with a number of arguments other than three |
| `value.contains(item)` | Receiver | `value .CONTAINS. item` |
| `value.concat(other)` | Receiver | `value \| other` |
| Any other function, such as `BOOL(...)` or `foo(...)` | Global | The function of the same name |

`timestamp(string)` is part of the CEL standard environment and is not declared.

## CEL with No Validation Expression Form

`celToVe` returns the error code `not-expressible` for each of these, with the position of the construct.

| CEL | Why It Has No Validation Expression Form |
|---|---|
| `a.b` | Field selection on anything but `LAST` |
| `LAST.a.b` | As above |
| `LAST(x)` | `LAST` is a variable and not a function |
| `a[0]` | Indexing |
| `{'a': 1}` | A map literal |
| `Msg{a: 1}` | A message literal |
| `-x` | Negation of anything but a number literal. A Validation Expression has signed numbers and no negation operator. |
| `null` | The grammar has no null value |
| `1u` | An unsigned integer |
| `0x1F` | A hexadecimal integer |
| `1e3` | A number with an exponent |
| `b'abc'` | A bytes literal |
| `x.startsWith('a')` | A receiver-style call other than `contains` and `concat` |
| `[1, 2].exists(i, i > 1)` | A macro |
| `size(x)` | A CEL standard function. The Validation Expression function `size` is `_size(x)`. |
| `x in 'A'` | A literal on the list side, which a Validation Expression reads as a list of one item |
| `'A'.contains(x)` | As above |
| `SET(1)` | `SET` of anything but a list literal |
| `UNION([a])` | A collection operator with one argument. The grammar gives it none, or two or more. |
| `timestamp(x)` | `timestamp` of anything but a timestamp string |
| `ISO_DATE('2023-13-01')` | `ISO_DATE` of anything but a date string |
| `foo_bar(1)` | A function name with an underscore |
| `_x` | A name that starts with an underscore and is not an escaped name |
| `TRUE` | A reserved word of the Validation Expression grammar that is not a special value |
| `[?x]` | An optional list element |

CEL that is a syntax error returns the error code `syntax-error`.

## What the Mapping Does Not Settle

The mapping is between the syntax of the two languages. It makes every expression of one a well-formed expression of the other. Whether a CEL evaluator then computes the value a Validation Expression evaluator would compute depends on the environment, and on points that RCP-19 does not state.

The known ones are the open questions below. This package does not answer them. RCP-19 is a RESO Transport Workgroup specification, so each question is for the Transport Workgroup to answer.

- **Arithmetic across types.** What is the result of an arithmetic operator whose operands have different types? The CEL language definition says "CEL does not allow overloading operators". The standard `+`, `-`, `*`, `/` and `%` are defined for operands of one numeric type, and `+` and `-` for a timestamp and a duration. The compliance tests that RCP-19 links add a decimal field to an integer field (`Tau + Two`) and a number to a date (`Date + 1`). RCP-19 does not define the result of either.
- **Comparison with `.EMPTY.`.** What is the result of comparing a value with `.EMPTY.`, for each comparison operator? The RCP-19 test file compares fields with `.EMPTY.` using every comparison operator, and RCP-19 does not define the result.
- **`.CONTAINS.` on a string.** Does `.CONTAINS.` test for a substring when its left side is a string? The CEL standard `contains` does. RCP-19 shows `.CONTAINS.` with a list and does not say what it does with a string.
- **Regular expressions.** Which regular expression syntax does `MATCH` follow? RCP-19 does not name one.
- **Set and list results.** Should a CEL environment keep the difference between a set and a list? RCP-19 describes which of `LIST()` or `SET()` the collection operators return, and CEL has no set type. Until this is answered, the environment functions carry that behavior.
