import { describe, expect, it } from 'vitest';
import {
  CEL_DECLARED_NAMES,
  ERROR_NOT_EXPRESSIBLE,
  SPECIAL_VALUE_NAMES,
  celToVe,
  parseCel,
  parseValidationExpression,
  veToCel
} from '../src/index.js';
import { codeOf, readMarkdownTables, tablesWithHeader } from './helpers/markdown-tables.js';
import { packagePath } from './helpers/paths.js';
import { expectRoundTrip } from './helpers/round-trip.js';

const tables = readMarkdownTables(packagePath('doc', 'MAPPING.md'));

const forwardTables = tablesWithHeader(tables, ['Validation Expression', 'CEL', 'Back to Validation Expression']);
const reverseTables = tablesWithHeader(tables, ['CEL', 'Validation Expression', 'Back to CEL']);
const spellingTables = tablesWithHeader(tables, ['Written', 'Returned', 'Why']);
const notExpressibleTables = tablesWithHeader(tables, ['CEL', 'Why It Has No Validation Expression Form']);
const variableTables = tablesWithHeader(tables, ['CEL Variable', 'Stands For']);
const functionTables = tablesWithHeader(tables, ['CEL Function', 'Call Style', 'Stands For']);
const nameTables = tablesWithHeader(tables, ['Group', 'Names']);

const sectionsOf = (found: typeof forwardTables): ReadonlyArray<string> => found.map(table => table.heading);

describe('doc/MAPPING.md has the tables the tests read', () => {
  it('one table for each group of constructs', () => {
    expect(sectionsOf(forwardTables)).toEqual([
      'Operators',
      'Precedence and Parentheses',
      'Literals',
      'Special Values',
      'Fields',
      'Functions',
      'Collections',
      'The One-Item List',
      'Names That CEL Already Uses'
    ]);
    expect(sectionsOf(reverseTables)).toEqual(['The One-Item List']);
    expect(sectionsOf(spellingTables)).toEqual(['Spelling That Is Not Kept']);
    expect(sectionsOf(notExpressibleTables)).toEqual(['CEL with No Validation Expression Form']);
    expect(sectionsOf(variableTables)).toEqual(['Variables']);
    expect(sectionsOf(functionTables)).toEqual(['Functions']);
    expect(sectionsOf(nameTables)).toEqual(['Names That CEL Already Uses']);
  });
});

describe.each(forwardTables.map(table => ({ heading: table.heading, rows: table.rows })))('doc/MAPPING.md, $heading', ({ rows }) => {
  describe.each(rows.map(row => ({ ve: codeOf(row[0]!), cel: codeOf(row[1]!), back: codeOf(row[2]!) })))('$ve', ({ ve, cel, back }) => {
    it(`becomes the CEL ${cel}`, () => {
      const result = veToCel(ve);
      expect(result).toMatchObject({ ok: true, output: cel });
    });

    it(`comes back as ${back}`, () => {
      const result = celToVe(cel);
      expect(result).toMatchObject({ ok: true, output: back });
    });

    it('is the same syntax tree in all three spellings', () => {
      const round = expectRoundTrip(ve);
      expect(round.cel).toBe(cel);
      expect(round.ve).toBe(back);
      expect(parseCel(cel)).toEqual({ ok: true, ast: round.ast });
      expect(parseValidationExpression(back)).toEqual({ ok: true, ast: round.ast });
    });
  });
});

describe.each(
  reverseTables.flatMap(table => table.rows).map(row => ({ cel: codeOf(row[0]!), ve: codeOf(row[1]!), back: codeOf(row[2]!) }))
)('doc/MAPPING.md, from CEL: $cel', ({ cel, ve, back }) => {
  it(`becomes the Validation Expression ${ve}`, () => {
    expect(celToVe(cel)).toMatchObject({ ok: true, output: ve });
  });

  it(`comes back as ${back}`, () => {
    expect(veToCel(ve)).toMatchObject({ ok: true, output: back });
  });

  it('is the same syntax tree in both languages', () => {
    expect(parseValidationExpression(ve)).toEqual(parseCel(cel));
  });
});

describe.each(spellingTables.flatMap(table => table.rows).map(row => ({ written: codeOf(row[0]!), returned: codeOf(row[1]!) })))(
  'doc/MAPPING.md, spelling that is not kept: $written',
  ({ written, returned }) => {
    it(`returns as ${returned}`, () => {
      expect(expectRoundTrip(written).ve).toBe(returned);
    });

    it('is the same syntax tree as what returns', () => {
      expect(parseValidationExpression(written)).toEqual(parseValidationExpression(returned));
    });
  }
);

describe.each(notExpressibleTables.flatMap(table => table.rows).map(row => ({ cel: codeOf(row[0]!) })))(
  'doc/MAPPING.md, CEL with no Validation Expression form: $cel',
  ({ cel }) => {
    it('is reported as not expressible, with a position', () => {
      const result = celToVe(cel);
      expect(result.ok).toBe(false);
      const errors = result.ok ? [] : result.errors;
      expect(errors.length).toBeGreaterThan(0);
      expect(errors.every(error => error.code === ERROR_NOT_EXPRESSIBLE)).toBe(true);
      expect(errors.every(error => error.message.endsWith('is not expressible as a Validation Expression'))).toBe(true);
      expect(
        errors.every(
          error => error.position.line === 1 && error.position.column >= 1 && error.position.offset === error.position.column - 1
        )
      ).toBe(true);
    });
  }
);

describe('doc/MAPPING.md, Environment', () => {
  const variables = variableTables.flatMap(table => table.rows).map(row => row[0]!);
  const documentedSpecials = variables.filter(cell => /^`[^`]+`$/.test(cell)).map(codeOf);

  it('lists LAST and every special value as a variable', () => {
    expect(documentedSpecials).toEqual(['LAST', ...SPECIAL_VALUE_NAMES]);
  });

  it.each(SPECIAL_VALUE_NAMES.map(name => ({ name })))('the variable $name is the special value .$name.', ({ name }) => {
    expect(celToVe(name)).toMatchObject({ ok: true, output: `.${name}.` });
    expect(veToCel(`.${name}.`)).toMatchObject({ ok: true, output: name });
  });

  it('lists the environment functions', () => {
    const functions = functionTables.flatMap(table => table.rows).map(row => row[0]!);
    expect(functions.slice(0, -1).map(codeOf)).toEqual([
      'ISO_DATE(string)',
      'SET(list)',
      'UNION(list)',
      'INTERSECTION(list)',
      'DIFFERENCE(list)',
      'MATCH(...)',
      'IIF(...)',
      'value.contains(item)',
      'value.concat(other)'
    ]);
  });

  it.each([
    ["ISO_DATE('2023-12-04')", '#2023-12-04#'],
    ['SET([a, b])', 'SET(a, b)'],
    ['UNION([a, b])', 'UNION(a, b)'],
    ['INTERSECTION([a, b])', 'INTERSECTION(a, b)'],
    ['DIFFERENCE([a, b])', 'DIFFERENCE(a, b)'],
    ['MATCH(a, b)', 'MATCH(a, b)'],
    ['IIF(a, b)', 'IIF(a, b)'],
    ['IIF(a, b, c)', 'IIF(a, b, c)'],
    ['value.contains(item)', 'value .CONTAINS. item'],
    ['value.concat(other)', 'value | other'],
    ['LAST.ListPrice', 'LAST ListPrice'],
    ["timestamp('2023-12-04T06:12:24.00Z')", '#2023-12-04T06:12:24.00Z#']
  ])('the environment form %s is %s', (cel, ve) => {
    expect(celToVe(cel)).toMatchObject({ ok: true, output: ve });
    expect(parseCel(cel)).toEqual(parseValidationExpression(ve));
  });
});

describe('doc/MAPPING.md, the names CEL already uses', () => {
  // `map` is both a macro and a type, so the document lists it in two groups.
  const documented = [
    ...new Set(
      nameTables
        .flatMap(table => table.rows)
        .flatMap(row => row[1]!.split(','))
        .map(cell => codeOf(cell.trim()))
    )
  ];

  it('lists exactly the names the code escapes', () => {
    expect([...documented].sort()).toEqual([...CEL_DECLARED_NAMES].sort());
  });

  it.each(documented.map(name => ({ name })))('the field $name is the CEL variable _$name, and comes back', ({ name }) => {
    expect(veToCel(name)).toMatchObject({ ok: true, output: `_${name}` });
    expect(celToVe(`_${name}`)).toMatchObject({ ok: true, output: name });
    // Unescaped, the name is CEL's own, so it never reads back as the field.
    expect(celToVe(name)).not.toMatchObject({ ok: true, output: name });
  });
});
