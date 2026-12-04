import { describe, expect, it } from 'vitest';
import { type Expression, celToVe, parseCel, parseValidationExpression, veToCel } from '../src/index.js';
import { OUTCOME_AMBIGUOUS, OUTCOME_PARSES, correctedOutcome, ratifiedOutcome } from './helpers/grammar-outcomes.js';
import { expectRoundTrip } from './helpers/round-trip.js';

const field = (name: string): Expression => ({ kind: 'field', name, last: false });
const text = (value: string): Expression => ({ kind: 'string', value });
const list = (...items: ReadonlyArray<Expression>): Expression => ({ kind: 'list', items });

const treeOf = (expression: string): Expression => {
  const parsed = parseValidationExpression(expression);
  if (!parsed.ok) throw new Error(`${expression} does not parse`);
  return parsed.ast;
};

describe('the one-item list', () => {
  describe('in the grammars', () => {
    // Two spaces around each token, because the ratified lexer turns a single space into a token.
    it.each(['(1)', "('A')", '(1)  .IN.  (1)'])('the ratified grammar reads %s in two ways', input => {
      expect(ratifiedOutcome(input)).toBe(OUTCOME_AMBIGUOUS);
    });

    it.each(['(1)', "('A')", '(1) .IN. (1)', '(x)', '((x))'])('the corrected grammar reads %s in one way', input => {
      expect(correctedOutcome(input)).toBe(OUTCOME_PARSES);
    });

    it.each(['()', '(1,2)', 'LIST(1)', 'SET(1)'])('neither grammar finds %s ambiguous', input => {
      expect(ratifiedOutcome(input)).toBe(OUTCOME_PARSES);
      expect(correctedOutcome(input)).toBe(OUTCOME_PARSES);
    });
  });

  describe('(x) is grouping', () => {
    it('(x) is the field x', () => {
      expect(treeOf('(x)')).toEqual(field('x'));
      expect(veToCel('(x)')).toMatchObject({ ok: true, output: 'x' });
    });

    it("('A') on its own is the string A", () => {
      expect(treeOf("('A')")).toEqual(text('A'));
      expect(veToCel("('A')")).toMatchObject({ ok: true, output: "'A'" });
    });

    it('any number of parentheses around one item is still grouping', () => {
      expect(treeOf('(((x)))')).toEqual(field('x'));
    });

    it('(x) as a function argument is the argument, not a list', () => {
      expect(treeOf('foo((x))')).toEqual({ kind: 'call', name: 'foo', arguments: [field('x')] });
    });
  });

  describe('no items, or two or more, is a list', () => {
    it('() is the empty list', () => {
      expect(treeOf('()')).toEqual(list());
      expect(veToCel('()')).toMatchObject({ ok: true, output: '[]' });
    });

    it('(x, y) is a list of two', () => {
      expect(treeOf('(x, y)')).toEqual(list(field('x'), field('y')));
      expect(veToCel('(x, y)')).toMatchObject({ ok: true, output: '[x, y]' });
    });

    it('((x), (y)) is a list of two items, each grouped', () => {
      expect(treeOf('((x), (y))')).toEqual(list(field('x'), field('y')));
    });

    it('((x, y)) is one list of two, grouped', () => {
      expect(treeOf('((x, y))')).toEqual(list(field('x'), field('y')));
    });
  });

  describe('LIST and SET are collections of any size', () => {
    it('LIST(x) is a list of one', () => {
      expect(treeOf('LIST(x)')).toEqual(list(field('x')));
      expect(veToCel('LIST(x)')).toMatchObject({ ok: true, output: '[x]' });
    });

    it('LIST((x)) is a list of one, and LIST((x, y)) is a list that holds one list', () => {
      expect(treeOf('LIST((x))')).toEqual(list(field('x')));
      expect(treeOf('LIST((x, y))')).toEqual(list(list(field('x'), field('y'))));
    });

    it('SET(x) is a set of one', () => {
      expect(treeOf('SET(x)')).toEqual({ kind: 'set', items: [field('x')] });
      expect(veToCel('SET(x)')).toMatchObject({ ok: true, output: 'SET([x])' });
    });
  });

  describe('a literal on the list side of .IN. or .CONTAINS. is a list of one item', () => {
    const statusInActive = { kind: 'binary', operator: 'in', left: field('Status'), right: list(text('Active')) };

    it.each(["Status .IN. ('Active')", "Status .IN. 'Active'", "Status .IN. LIST('Active')", "Status .IN. (('Active'))"])(
      '%s tests membership in a list that holds Active',
      expression => {
        expect(treeOf(expression)).toEqual(statusInActive);
        expect(veToCel(expression)).toMatchObject({ ok: true, output: "Status in ['Active']" });
      }
    );

    it("x .IN. ('A') becomes x in ['A'], and comes back as x .IN. LIST('A')", () => {
      expect(veToCel("x .IN. ('A')")).toMatchObject({ ok: true, output: "x in ['A']" });
      expect(celToVe("x in ['A']")).toMatchObject({ ok: true, output: "x .IN. LIST('A')" });
      expect(expectRoundTrip("x .IN. ('A')").ve).toBe("x .IN. LIST('A')");
    });

    it('the list side of .CONTAINS. is the left operand', () => {
      expect(treeOf("('A') .CONTAINS. x")).toEqual({ kind: 'binary', operator: 'contains', left: list(text('A')), right: field('x') });
      expect(veToCel("('A') .CONTAINS. x")).toMatchObject({ ok: true, output: "['A'].contains(x)" });
    });

    it.each([
      ['an integer', 'x .IN. (3)', 'x in [3]'],
      ['a negative integer', 'x .IN. (-3)', 'x in [-3]'],
      ['a decimal', 'x .IN. (3.5)', 'x in [3.5]'],
      ['a date', 'x .IN. (#2023-12-04#)', "x in [ISO_DATE('2023-12-04')]"],
      ['a timestamp', 'x .IN. (#2023-12-04T06:12:24.00Z#)', "x in [timestamp('2023-12-04T06:12:24.00Z')]"],
      ['a boolean', 'x .IN. (.TRUE.)', 'x in [true]']
    ])('%s is a literal', (_kind, expression, cel) => {
      expect(expectRoundTrip(expression).cel).toBe(cel);
    });

    it.each([
      ['a field', 'x .IN. (Allowed)', 'x in Allowed'],
      ['the last value of a field', 'x .IN. (LAST Allowed)', 'x in LAST.Allowed'],
      ['a function call', 'x .IN. (allowed())', 'x in allowed()'],
      ['a special value', 'x .IN. (.EMPTY.)', 'x in EMPTY'],
      ['a computed value', 'x .IN. (1 + 2)', 'x in 1 + 2'],
      ['a list', 'x .IN. (1, 2)', 'x in [1, 2]'],
      ['a set', 'x .IN. (SET(1))', 'x in SET([1])']
    ])('%s is left as written', (_kind, expression, cel) => {
      expect(expectRoundTrip(expression).cel).toBe(cel);
    });

    it('a literal on the other side is left as written', () => {
      expect(veToCel("'A' .IN. x")).toMatchObject({ ok: true, output: "'A' in x" });
      expect(veToCel("x .CONTAINS. 'A'")).toMatchObject({ ok: true, output: "x.contains('A')" });
    });

    it('the rule applies to .IN. and .CONTAINS. only', () => {
      expect(veToCel("x = ('A')")).toMatchObject({ ok: true, output: "x == 'A'" });
    });
  });

  describe('from CEL, a list is always written LIST(...)', () => {
    it('[y] is written LIST(y), never (y)', () => {
      expect(celToVe('[y]')).toMatchObject({ ok: true, output: 'LIST(y)' });
      expect(parseCel('[y]')).toEqual({ ok: true, ast: list(field('y')) });
      expect(treeOf('LIST(y)')).toEqual(list(field('y')));
      expect(treeOf('(y)')).not.toEqual(list(field('y')));
    });

    it.each([
      ['[]', 'LIST()'],
      ['[y]', 'LIST(y)'],
      ['[y, z]', 'LIST(y, z)'],
      ['[[y]]', 'LIST(LIST(y))'],
      ['x in [y]', 'x .IN. LIST(y)'],
      ['[y].contains(x)', 'LIST(y) .CONTAINS. x'],
      ['SET([y])', 'SET(y)']
    ])('%s is written %s and reads back as the same tree', (cel, ve) => {
      expect(celToVe(cel)).toMatchObject({ ok: true, output: ve });
      expect(parseValidationExpression(ve)).toEqual(parseCel(cel));
      expect(veToCel(ve)).toMatchObject({ ok: true, output: cel });
    });

    it('a CEL literal on the list side has no Validation Expression form, because it would read back as a list', () => {
      expect(celToVe("x in 'A'").ok).toBe(false);
      expect(celToVe("'A'.contains(x)").ok).toBe(false);
    });
  });
});
