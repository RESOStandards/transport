import { describe, expect, it } from 'vitest';
import { parseValidationExpression } from '../src/index.js';
import {
  OUTCOME_AMBIGUOUS,
  OUTCOME_PARSES,
  OUTCOME_STOPS_EARLY,
  OUTCOME_SYNTAX_ERROR,
  correctedOutcome,
  ratifiedOutcome
} from './helpers/grammar-outcomes.js';
import { codeOf, readMarkdownTables, tablesWithHeader } from './helpers/markdown-tables.js';
import { packagePath } from './helpers/paths.js';
import { readRcp19Tests } from './helpers/rcp-19-tests.js';

const DEVIATION_COUNT = 22;

const tables = readMarkdownTables(packagePath('grammar', 'DEVIATIONS.md'));
const [deviations] = tablesWithHeader(tables, ['#', 'Change', 'Input', 'Ratified', 'Corrected', 'Follows']);

describe('grammar/DEVIATIONS.md', () => {
  it('has the table of deviations, numbered in order', () => {
    expect(deviations).toBeDefined();
    expect(deviations!.rows.map(row => row[0])).toEqual(Array.from({ length: DEVIATION_COUNT }, (_, index) => String(index + 1)));
  });

  describe.each(
    deviations!.rows.map(row => ({ number: row[0], input: codeOf(row[2]!), ratified: row[3], corrected: row[4], follows: row[5] }))
  )('deviation $number: $input', ({ input, ratified, corrected, follows }) => {
    it(`ratified grammar: ${ratified}`, () => {
      expect(ratifiedOutcome(input)).toBe(ratified);
    });

    it(`corrected grammar: ${corrected}`, () => {
      expect(correctedOutcome(input)).toBe(corrected);
    });

    it('changes the outcome', () => {
      expect(correctedOutcome(input)).not.toBe(ratifiedOutcome(input));
    });

    it('names the text it follows', () => {
      expect(follows).toMatch(/^(Specification|Ratified grammar|Test file)/);
    });
  });

  it('uses only the four documented outcomes', () => {
    const outcomes = new Set(deviations!.rows.flatMap(row => [row[3], row[4]]));
    expect(
      [...outcomes].every(outcome =>
        [OUTCOME_PARSES, OUTCOME_AMBIGUOUS, OUTCOME_STOPS_EARLY, OUTCOME_SYNTAX_ERROR].some(known => known === outcome)
      )
    ).toBe(true);
  });
});

describe('the counts in grammar/DEVIATIONS.md', () => {
  const expressions = readRcp19Tests();

  it('the ratified grammar parses 45 of the 487 expressions in the RCP-19 test file', () => {
    expect(expressions).toHaveLength(487);
    expect(
      expressions.filter(expression => ratifiedOutcome(expression) === OUTCOME_PARSES || ratifiedOutcome(expression) === OUTCOME_AMBIGUOUS)
    ).toHaveLength(45);
  });

  it('the corrected grammar parses all 487, none of them ambiguously', () => {
    expect(expressions.filter(expression => correctedOutcome(expression) === OUTCOME_PARSES)).toHaveLength(487);
  });
});

describe('points kept as ratified', () => {
  it.each([
    ['NULL is a reserved word and not a value', 'NULL'],
    [
      'the Section 2.2 example of the specification, which ends with NULL',
      "IIF(LAST StandardStatus != 'Closed' .AND. StandardStatus = 'Closed', #2023-12-04#, NULL)"
    ],
    ['the uppercase .ANY.', '.ANY.'],
    ['a timestamp without the dot after the seconds', '#2023-12-04T06:12:24Z#'],
    ['a word operator', 'ListPrice GT LAST ListPrice * 2'],
    ['a single quote inside a single-quoted term', "'it\\'s'"],
    ['a backslash escape other than the two that were added', "'a\\nb'"],
    ['a sign on a field', '-ListPrice'],
    ['a function name with an underscore', 'foo_bar()'],
    ['an empty comment', '/**/ 1'],
    ['.NOT. as the operand of a comparison', '1 = .NOT. 2'],
    ['a chain of comparisons', '1 < 2 < 3']
  ])('%s is a syntax error: %s', (_point, input) => {
    expect(correctedOutcome(input)).toBe(OUTCOME_SYNTAX_ERROR);
    expect(parseValidationExpression(input).ok).toBe(false);
  });

  it.each([
    ['the lowercase .any.', '.any.'],
    ['a timestamp with the dot and no digits after it', '#2023-12-04T06:12:24.Z#'],
    [
      'the Section 2.2 example with .EMPTY. in place of NULL',
      "IIF(LAST StandardStatus != 'Closed' .AND. StandardStatus = 'Closed', #2023-12-04#, .EMPTY.)"
    ],
    ['concatenation with one pipe, the ratified spelling', "'a' | 'b'"],
    ['a list of two items in parentheses', '(1, 2)'],
    ['an empty list in parentheses', '()'],
    ['a comment', '1 /* one */ + 2 // two']
  ])('%s parses: %s', (_point, input) => {
    expect(correctedOutcome(input)).toBe(OUTCOME_PARSES);
    expect(parseValidationExpression(input).ok).toBe(true);
  });
});
