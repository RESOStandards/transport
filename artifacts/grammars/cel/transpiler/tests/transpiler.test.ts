import { describe, expect, it } from 'vitest';
import {
  ERROR_NOT_EXPRESSIBLE,
  ERROR_SYNTAX,
  LANGUAGE_CEL,
  LANGUAGE_VE,
  celToVe,
  parseCel,
  parseValidationExpression,
  printCel,
  printValidationExpression,
  veToCel
} from '../src/index.js';
import { expectRoundTrip } from './helpers/round-trip.js';

describe('veToCel', () => {
  it('returns the CEL and the syntax tree', () => {
    expect(veToCel('ListPrice > 0')).toEqual({
      ok: true,
      output: 'ListPrice > 0',
      ast: {
        kind: 'binary',
        operator: 'gt',
        left: { kind: 'field', name: 'ListPrice', last: false },
        right: { kind: 'integer', value: '0' }
      }
    });
  });

  it('translates the examples of RCP-19 Section 2.1.2', () => {
    expect(veToCel('3 + 5')).toMatchObject({ output: '3 + 5' });
    expect(veToCel('1 * 3 + 2 - 5')).toMatchObject({ output: '1 * 3 + 2 - 5' });
    expect(veToCel("LAST Status != 'Sold'")).toMatchObject({ output: "LAST.Status != 'Sold'" });
    expect(veToCel('ListPrice != LAST ListPrice')).toMatchObject({ output: 'ListPrice != LAST.ListPrice' });
    expect(veToCel("foo('bar', 'baz', 42)")).toMatchObject({ output: "foo('bar', 'baz', 42)" });
  });

  it('keeps the grouping that changes the meaning of the two complex examples of RCP-19', () => {
    const grouped =
      "ListPrice > 5.01 .AND. (1, 2, 3) .CONTAINS. 3 .OR. (Status .IN. ('Active', 'Pending') .AND. .MEMBER_MLS_SECURITY_CLASS. != 'Admin')";
    const ungrouped =
      "ListPrice > 5.01 .AND. (1, 2, 3) .CONTAINS. 3 .OR. Status .IN. ('Active', 'Pending') .AND. .MEMBER_MLS_SECURITY_CLASS. != 'Admin'";
    const cel = "ListPrice > 5.01 && [1, 2, 3].contains(3) || Status in ['Active', 'Pending'] && MEMBER_MLS_SECURITY_CLASS != 'Admin'";
    // .AND. binds more tightly than .OR., so in this pair the parentheses group what was already grouped.
    expect(expectRoundTrip(grouped).cel).toBe(cel);
    expect(expectRoundTrip(ungrouped).cel).toBe(cel);
    // Moving the parentheses changes the tree, and the CEL keeps the change.
    const regrouped =
      "ListPrice > 5.01 .AND. ((1, 2, 3) .CONTAINS. 3 .OR. Status .IN. ('Active', 'Pending')) .AND. .MEMBER_MLS_SECURITY_CLASS. != 'Admin'";
    expect(expectRoundTrip(regrouped).cel).toBe(
      "ListPrice > 5.01 && ([1, 2, 3].contains(3) || Status in ['Active', 'Pending']) && MEMBER_MLS_SECURITY_CLASS != 'Admin'"
    );
  });

  it('translates the Rules Resource example of RCP-19 Section 2.2 once NULL is written .EMPTY.', () => {
    expect(veToCel("IIF(LAST StandardStatus != 'Closed' .AND. StandardStatus = 'Closed', #2023-12-04#, .EMPTY.)")).toMatchObject({
      ok: true,
      output: "LAST.StandardStatus != 'Closed' && StandardStatus == 'Closed' ? ISO_DATE('2023-12-04') : EMPTY"
    });
  });

  it('ignores comments and white space', () => {
    expect(veToCel('  1 /* one */\n+\t2 // two')).toMatchObject({ ok: true, output: '1 + 2' });
    expect(veToCel('.NOT..NOT.(T.OR.F)')).toMatchObject({ ok: true, output: '!!(T || F)' });
  });

  it('reports a syntax error with its position', () => {
    expect(veToCel('ListPrice >')).toEqual({
      ok: false,
      errors: [
        {
          code: ERROR_SYNTAX,
          language: LANGUAGE_VE,
          message: "no viable alternative at input 'ListPrice>'",
          position: { line: 1, column: 12, offset: 11 }
        }
      ]
    });
  });

  it('reports the line and the offset of an error on a later line', () => {
    const result = veToCel('ListPrice > 0\n.AND. $');
    expect(result.ok).toBe(false);
    expect(result.ok ? [] : result.errors.map(error => error.position)).toEqual([{ line: 2, column: 7, offset: 20 }]);
  });

  it('reports a character that is not in the language', () => {
    const result = veToCel('ListPrice ~ 1');
    expect(result.ok ? [] : result.errors[0]).toEqual({
      code: ERROR_SYNTAX,
      language: LANGUAGE_VE,
      message: "token recognition error at: '~'",
      position: { line: 1, column: 11, offset: 10 }
    });
  });

  it.each(['', '   ', ')', 'a b', '1 +', "'unterminated", 'LIST(1', '.TRUE', 'foo(,)', '#2023-12-04', '\u0000'])(
    'returns errors and does not throw for %j',
    input => {
      const result = veToCel(input);
      expect(result.ok).toBe(false);
      expect(result.ok ? [] : result.errors.every(error => error.code === ERROR_SYNTAX && error.language === LANGUAGE_VE)).toBe(true);
    }
  );
});

describe('celToVe', () => {
  it('returns the Validation Expression and the syntax tree', () => {
    expect(celToVe('ListPrice > 0')).toEqual({
      ok: true,
      output: 'ListPrice > 0',
      ast: {
        kind: 'binary',
        operator: 'gt',
        left: { kind: 'field', name: 'ListPrice', last: false },
        right: { kind: 'integer', value: '0' }
      }
    });
  });

  it('accepts other spellings of the CEL that veToCel writes', () => {
    expect(celToVe('  ( ListPrice>0 )&&\n!( a==b ) // comment')).toMatchObject({ ok: true, output: 'ListPrice > 0 .AND. .NOT. a = b' });
    expect(celToVe('"A"')).toMatchObject({ ok: true, output: "'A'" });
    expect(celToVe('[1, 2,]')).toMatchObject({ ok: true, output: 'LIST(1, 2)' });
    expect(celToVe('IIF(a, b, c)')).toMatchObject({ ok: true, output: 'IIF(a, b, c)' });
    expect(celToVe('a ? b : c ? d : e')).toMatchObject({ ok: true, output: 'IIF(a, b, IIF(c, d, e))' });
  });

  it('reports a syntax error with its position', () => {
    expect(celToVe('ListPrice >')).toEqual({
      ok: false,
      errors: [
        {
          code: ERROR_SYNTAX,
          language: LANGUAGE_CEL,
          message: expect.stringContaining("mismatched input '<EOF>'"),
          position: { line: 1, column: 12, offset: 11 }
        }
      ]
    });
  });

  it('reports CEL that has no Validation Expression form, with the position of the construct', () => {
    expect(celToVe('ListPrice > 0 && listing.price > 0')).toEqual({
      ok: false,
      errors: [
        {
          code: ERROR_NOT_EXPRESSIBLE,
          language: LANGUAGE_CEL,
          message: 'Field selection (.price) on anything but LAST is not expressible as a Validation Expression',
          position: { line: 1, column: 25, offset: 24 }
        }
      ]
    });
  });

  it('reports every construct that has no Validation Expression form in one pass', () => {
    const result = celToVe('a[0] > 1u ||\n  size(x) == null');
    expect(result.ok ? [] : result.errors.map(error => [error.code, error.position.line, error.position.column])).toEqual([
      [ERROR_NOT_EXPRESSIBLE, 1, 2],
      [ERROR_NOT_EXPRESSIBLE, 1, 8],
      [ERROR_NOT_EXPRESSIBLE, 2, 3],
      [ERROR_NOT_EXPRESSIBLE, 2, 14]
    ]);
  });

  it.each(['', '1 +', 'a b', "'unterminated", '[1', 'a ? b', '@', '"\\q"'])('returns syntax errors and does not throw for %j', input => {
    const result = celToVe(input);
    expect(result.ok).toBe(false);
    expect(result.ok ? [] : result.errors.every(error => error.code === ERROR_SYNTAX && error.language === LANGUAGE_CEL)).toBe(true);
  });

  it('reads negative numbers, however the minus signs are written', () => {
    expect(celToVe('-1')).toMatchObject({ ok: true, output: '-1' });
    expect(celToVe('- 1.5')).toMatchObject({ ok: true, output: '-1.5' });
    expect(celToVe('--1')).toMatchObject({ ok: true, output: '1' });
    expect(celToVe('a - -1')).toMatchObject({ ok: true, output: 'a - -1' });
    expect(celToVe('-(1)')).toMatchObject({ ok: true, output: '-1' });
  });

  it('reads LAST only as a field selection on the variable LAST', () => {
    expect(celToVe('LAST.ListPrice')).toMatchObject({ ok: true, output: 'LAST ListPrice' });
    expect(celToVe('LAST._in')).toMatchObject({ ok: true, output: 'LAST in' });
    expect(celToVe('LAST').ok).toBe(false);
    expect(celToVe('LAST.EMPTY').ok).toBe(false);
    expect(celToVe('LAST.?ListPrice').ok).toBe(false);
    expect(celToVe('LAST.`ListPrice`').ok).toBe(false);
    expect(celToVe('.LAST.ListPrice').ok).toBe(false);
    expect(celToVe('LAST.ListPrice.x').ok).toBe(false);
  });
});

describe('strings', () => {
  it.each([
    ['plain text', "'abc'", 'abc', "'abc'", "'abc'"],
    ['double quotes', '"abc"', 'abc', "'abc'", "'abc'"],
    ['the empty string', "''", '', "''", "''"],
    ['a single quote', '"it\'s"', "it's", '"it\'s"', '"it\'s"'],
    ['a double quote in single quotes', '\'say "hi"\'', 'say "hi"', '\'say "hi"\'', '\'say "hi"\''],
    ['an escaped double quote', '"say \\"hi\\""', 'say "hi"', '\'say "hi"\'', '\'say "hi"\''],
    ['both kinds of quote', '"it\'s \\"x\\""', 'it\'s "x"', "'it\\'s \"x\"'", '"it\'s \\"x\\""'],
    ['a backslash', "'a\\\\b'", 'a\\b', "'a\\\\b'", "'a\\\\b'"],
    ['a line break', "'a\nb'", 'a\nb', "'a\\nb'", "'a\nb'"],
    ['a carriage return', "'a\rb'", 'a\rb', "'a\\rb'", "'a\rb'"],
    ['a character outside ASCII', "'Æon ☂ 😀'", 'Æon ☂ 😀', "'Æon ☂ 😀'", "'Æon ☂ 😀'"]
  ])('%s keeps its text', (_name, ve, value, cel, veBack) => {
    expect(parseValidationExpression(ve)).toEqual({ ok: true, ast: { kind: 'string', value } });
    expect(veToCel(ve)).toMatchObject({ ok: true, output: cel });
    expect(parseCel(cel)).toEqual({ ok: true, ast: { kind: 'string', value } });
    expect(celToVe(cel)).toMatchObject({ ok: true, output: veBack });
    expect(parseValidationExpression(veBack)).toEqual({ ok: true, ast: { kind: 'string', value } });
  });

  it.each([
    ['a tab escape', "'a\\tb'", 'a\tb'],
    ['every simple escape', "'\\a\\b\\f\\n\\r\\t\\v\\\\\\?\\\"\\'\\`'", '\u0007\b\f\n\r\t\v\\?"\'`'],
    ['a hexadecimal escape', "'\\x41\\XFF'", 'Aÿ'],
    ['an octal escape', "'\\101\\377'", 'Aÿ'],
    ['a four-digit Unicode escape', "'\\u2602'", '☂'],
    ['an eight-digit Unicode escape', "'\\U0001F600'", '😀'],
    ['a raw string', "r'\\d+'", '\\d+'],
    ['a raw string with an uppercase prefix', 'R"\\d+"', '\\d+'],
    ['a triple-quoted string', "'''it's\n\"here\"'''", 'it\'s\n"here"'],
    ['a triple-quoted string in double quotes', '"""a\\tb"""', 'a\tb'],
    ['a raw triple-quoted string', "r'''a\\tb'''", 'a\\tb']
  ])('reads the CEL string form: %s', (_name, cel, value) => {
    expect(parseCel(cel)).toEqual({ ok: true, ast: { kind: 'string', value } });
    const ve = celToVe(cel);
    expect(ve.ok && parseValidationExpression(ve.output)).toEqual({ ok: true, ast: { kind: 'string', value } });
    expect(ve.ok && expectRoundTrip(ve.output).ast).toEqual({ kind: 'string', value });
  });

  it.each(["'\\uD800'", "'\\UFFFFFFFF'", "'\\U00110000'"])('reports %s, an escape that is not a Unicode character', cel => {
    expect(celToVe(cel)).toMatchObject({ ok: false, errors: [{ code: ERROR_NOT_EXPRESSIBLE }] });
  });

  it('keeps the regular expressions of the RCP-19 test file character for character', () => {
    const expression = "MATCH(PublicRemarks, '\\\\D?\\\\d{3}-\\\\d{4}\\\\D?')";
    const round = expectRoundTrip(expression);
    expect(round.ast).toEqual({
      kind: 'call',
      name: 'MATCH',
      arguments: [
        { kind: 'field', name: 'PublicRemarks', last: false },
        { kind: 'string', value: '\\D?\\d{3}-\\d{4}\\D?' }
      ]
    });
    expect(round.cel).toBe(expression);
    expect(round.ve).toBe(expression);
  });
});

describe('numbers', () => {
  it.each([
    ['0', '0'],
    ['007', '007'],
    ['+7', '7'],
    ['-7', '-7'],
    ['- 7', '-7'],
    ['-0', '-0'],
    ['12345678901234567890123456789', '12345678901234567890123456789'],
    ['3.14159', '3.14159'],
    ['-0.50', '-0.50'],
    ['+2.0', '2.0'],
    ['0.1000000000000000000000000001', '0.1000000000000000000000000001']
  ])('%s is written %s in both languages, digit for digit', (ve, text) => {
    const round = expectRoundTrip(ve);
    expect(round.cel).toBe(text);
    expect(round.ve).toBe(text);
  });

  it('tells an integer from a decimal', () => {
    expect(parseValidationExpression('2')).toEqual({ ok: true, ast: { kind: 'integer', value: '2' } });
    expect(parseValidationExpression('2.0')).toEqual({ ok: true, ast: { kind: 'decimal', value: '2.0' } });
  });

  it('reads a minus between two operands as subtraction', () => {
    expect(expectRoundTrip('1 -2').cel).toBe('1 - 2');
    expect(expectRoundTrip('1 - -2').cel).toBe('1 - -2');
    expect(expectRoundTrip('a -1').cel).toBe('a - 1');
  });

  it('puts a negative number in parentheses where CEL would read the minus as negating a call', () => {
    expect(expectRoundTrip('-1 | x').cel).toBe('(-1).concat(x)');
    expect(expectRoundTrip('.NOT. -1').cel).toBe('!(-1)');
  });
});

describe('dates and timestamps', () => {
  it.each([
    ['#2023-12-04#', "ISO_DATE('2023-12-04')", '#2023-12-04#'],
    ['#2023-12-04T06:12:24.00Z#', "timestamp('2023-12-04T06:12:24.00Z')", '#2023-12-04T06:12:24.00Z#'],
    ['#2023-12-04T06:12:24.123456Z#', "timestamp('2023-12-04T06:12:24.123456Z')", '#2023-12-04T06:12:24.123456Z#'],
    ['#2023-12-04T06:12:24.Z#', "timestamp('2023-12-04T06:12:24Z')", '#2023-12-04T06:12:24.Z#'],
    ['#2023-12-04T06:12:24.00-7:00#', "timestamp('2023-12-04T06:12:24.00-07:00')", '#2023-12-04T06:12:24.00-07:00#'],
    ['#2023-12-04T06:12:24.00+7:00#', "timestamp('2023-12-04T06:12:24.00+07:00')", '#2023-12-04T06:12:24.00+07:00#'],
    ['#2023-12-04T23:59:59.+12:30#', "timestamp('2023-12-04T23:59:59+12:30')", '#2023-12-04T23:59:59.+12:30#']
  ])('%s is %s', (ve, cel, veBack) => {
    const round = expectRoundTrip(ve);
    expect(round.cel).toBe(cel);
    expect(round.ve).toBe(veBack);
  });

  it.each([
    '#2023-13-04#',
    '#2023-12-40#',
    '#23-12-04#',
    '#2023-12-04T24:00:00.Z#',
    '#2023-12-04T06:60:00.Z#',
    '#2023-12-04T06:12:24.00+13:00#'
  ])('%s is out of range and is a syntax error', ve => {
    expect(veToCel(ve).ok).toBe(false);
  });

  it.each([
    "timestamp('2023-12-04T06:12:24.00-7:00')",
    "timestamp('2023-12-04t06:12:24Z')",
    "timestamp('2023-12-04T06:12:24')",
    "timestamp('2023-12-04')",
    "timestamp('2023-12-04T06:12:24Z', 1)",
    'timestamp(CloseDate)',
    "ISO_DATE('2023-12-04T06:12:24Z')",
    "ISO_DATE('12/04/2023')",
    'ISO_DATE(CloseDate)',
    'ISO_DATE()'
  ])('%s is not a form the grammar can write, and is not expressible', cel => {
    expect(celToVe(cel)).toMatchObject({ ok: false, errors: [{ code: ERROR_NOT_EXPRESSIBLE }] });
  });

  it('a string that looks like a timestamp stays a string', () => {
    expect(expectRoundTrip('OriginalEntryTimestamp < "2023-06-15T16:00:00Z"').cel).toBe("OriginalEntryTimestamp < '2023-06-15T16:00:00Z'");
  });
});

describe('names', () => {
  it('a field name can have underscores after its first letter, and a function name cannot', () => {
    expect(expectRoundTrip('ZL_ExpirationReminderSentTimestamp').cel).toBe('ZL_ExpirationReminderSentTimestamp');
    expect(veToCel('ZL_Function()').ok).toBe(false);
    expect(veToCel('_Field').ok).toBe(false);
  });

  it('a reserved word is not a field name or a function name', () => {
    expect(veToCel('LIST').ok).toBe(false);
    expect(veToCel('TODAY').ok).toBe(false);
    expect(veToCel('EMPTY()').ok).toBe(false);
    expect(veToCel('any').ok).toBe(false);
  });

  it('a name that only starts with a reserved word is a name', () => {
    expect(expectRoundTrip('LASTNAME').cel).toBe('LASTNAME');
    expect(expectRoundTrip('LISTING(SETTING)').cel).toBe('LISTING(SETTING)');
    expect(expectRoundTrip('Today').cel).toBe('Today');
    expect(expectRoundTrip('Null = .EMPTY.').cel).toBe('Null == EMPTY');
  });

  it('a function and a field with the same name stay apart', () => {
    expect(expectRoundTrip('foo(foo)').cel).toBe('foo(foo)');
    expect(expectRoundTrip('contains(concat)').cel).toBe('_contains(concat)');
  });

  it('an escaped name is read back only when its unescaped form is a name CEL uses', () => {
    expect(celToVe('_size(x)')).toMatchObject({ ok: true, output: 'size(x)' });
    expect(celToVe('_ListPrice').ok).toBe(false);
    expect(celToVe('_foo(x)').ok).toBe(false);
    expect(celToVe('__in').ok).toBe(false);
  });

  it('a CEL name that a Validation Expression would read as something else is not expressible', () => {
    expect(celToVe('size(x)').ok).toBe(false);
    expect(celToVe('type').ok).toBe(false);
    expect(celToVe('LIST(x)').ok).toBe(false);
    expect(celToVe('NULL').ok).toBe(false);
    expect(celToVe('TODAY()').ok).toBe(false);
    expect(celToVe('_exists_one(x)').ok).toBe(false);
  });
});

describe('printing a syntax tree', () => {
  it('writes each language from a tree built by hand', () => {
    const tree = {
      kind: 'binary',
      operator: 'and',
      left: { kind: 'not', operand: { kind: 'field', name: 'Closed', last: true } },
      right: { kind: 'set', items: [{ kind: 'integer', value: '1' }] }
    } as const;
    expect(printValidationExpression(tree)).toBe('.NOT. LAST Closed .AND. SET(1)');
    expect(printCel(tree)).toBe('!LAST.Closed && SET([1])');
    expect(parseValidationExpression(printValidationExpression(tree))).toEqual({ ok: true, ast: tree });
    expect(parseCel(printCel(tree))).toEqual({ ok: true, ast: tree });
  });

  it.each([
    ['or inside and', '(a .OR. b) .AND. c'],
    ['and inside or on the right', 'a .OR. (b .OR. c)'],
    ['not of an and', '.NOT. (a .AND. b)'],
    ['not inside a comparison', '(.NOT. a) < b'],
    ['equality inside a comparison', '(a = b) > (c != d)'],
    ['a comparison inside containment', '(a < b) .IN. (c > d)'],
    ['containment inside containment', '(a .IN. b) .CONTAINS. (c .IN. d)'],
    ['subtraction on the right of subtraction', 'a - (b - c)'],
    ['division on the right of multiplication', 'a * (b / c)'],
    ['a sum inside a product', '(a + b) * (c - d)'],
    ['concatenation with a sum', '(a + b) | (c + d)'],
    ['concatenation on the right of a sum', 'a + (b | c)'],
    ['a logical operand of a function', 'foo(a .OR. b, .NOT. c)'],
    ['a conditional inside a conditional', 'IIF(IIF(a, b, c), IIF(d, e, f), IIF(g, h, i))'],
    ['a conditional as an operand', 'IIF(a, 1, 2) + IIF(b, 3, 4)'],
    ['a conditional on the list side', 'x .IN. IIF(a, LIST(1), LIST(2))'],
    ['a conditional as a receiver', 'IIF(a, b, c) | d'],
    ['an or inside a conditional', 'IIF(a .OR. b, c .OR. d, e .OR. f)'],
    ['a deeply nested expression', '((((a + 1) * 2) .MOD. 3) = 0) .AND. (.NOT. (b .IN. (c, (d, e))))']
  ])('keeps the grouping of %s', (_name, expression) => {
    expectRoundTrip(expression);
  });
});
