# RCP-19 Test File

`tests.txt` is the test file that accompanies the ratified RCP-19 grammar, copied unchanged from [`RESOStandards/transport`](https://github.com/RESOStandards/transport/blob/main/artifacts/grammars/rcp-19/tests.txt) at commit `6c94f12516c3ebae9a569f74e063a698d40ee2f7`. It is covered by the [RESO EULA](https://www.reso.org/eula/).

## Format

The file has 493 lines and holds 487 expressions.

- A line that is not blank is one expression, taken exactly as written. Line 474, `""`, is an expression: the empty string.
- Lines 4 through 10 are one expression that spans several lines. A blank line opens the block and the next blank line closes it. Inside the block a double quote is written twice, as it is in a quoted CSV field, so `""Active""` stands for `"Active"`. Outside the block quotes are not doubled.

Some expressions appear more than once. `tests/helpers/rcp-19-tests.ts` reads the file by these two rules, and the test suite checks the count.
