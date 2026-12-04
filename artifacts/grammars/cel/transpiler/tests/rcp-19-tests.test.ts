import { describe, expect, it } from 'vitest';
import { parseValidationExpression } from '../src/index.js';
import { readRcp19Tests } from './helpers/rcp-19-tests.js';
import { expectRoundTrip } from './helpers/round-trip.js';

const expressions = readRcp19Tests();
const distinct = [...new Set(expressions)];

describe('the RCP-19 test file', () => {
  it('holds 487 expressions, 416 of them distinct', () => {
    expect(expressions).toHaveLength(487);
    expect(distinct).toHaveLength(416);
  });

  it('has one expression that spans several lines, with its doubled quotes read as single quotes', () => {
    const multiLine = expressions.filter(expression => expression.includes('\n'));
    expect(multiLine).toHaveLength(1);
    expect(multiLine[0]).toContain('MlsStatus .IN. SET("Active","Active Under Contract","Coming Soon","Hold","Pending")');
    expect(multiLine[0]).not.toContain('""');
    expect(expectRoundTrip(multiLine[0]!).cel).toBe(
      "OriginalEntryTimestamp < '2023-06-15T16:00:00Z' || " +
        "!(MlsStatus in SET(['Active', 'Active Under Contract', 'Coming Soon', 'Hold', 'Pending'])) || " +
        'ExpirationDate >= TODAY'
    );
  });

  it('keeps the empty string on line 474 as an expression', () => {
    expect(expressions).toContain('""');
    expect(parseValidationExpression('""')).toEqual({ ok: true, ast: { kind: 'string', value: '' } });
  });

  // Every expression goes to CEL, back to a Validation Expression and to CEL again. The syntax trees
  // are compared at each step, not the text.
  it.each(distinct.map(expression => ({ expression })))('round-trips $expression', ({ expression }) => {
    expectRoundTrip(expression);
  });
});
