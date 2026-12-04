import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { describe, expect, it } from 'vitest';
import { parseValidationExpression } from '../src/index.js';
import { expectRoundTrip } from './helpers/round-trip.js';

// Zenlist's public RCP-19 compliance tests (https://github.com/zenlist/reso-rcp19-compliance-tests, MIT license) are not
// included in this folder. To run this file against them, check out that repository at the commit below and set
// RCP19_COMPLIANCE_TESTS to its tests/ folder. Without it, the file is skipped. The commands are in the README's appendix.

/** The commit of the compliance tests the counts below were measured on. */
const COMPLIANCE_TESTS_COMMIT = '06c00512f74a386fced78f56cef40b3184c7d6bf';

const testsDir = process.env.RCP19_COMPLIANCE_TESTS;

interface Check {
  readonly expr: string;
  readonly error?: boolean;
}

interface TestSet {
  readonly name: string;
  readonly checks: ReadonlyArray<Check>;
}

const files: ReadonlyArray<string> =
  testsDir === undefined
    ? []
    : readdirSync(testsDir)
        .filter(name => name.endsWith('.json'))
        .sort();

const readTestSets = (file: string): ReadonlyArray<TestSet> =>
  testsDir === undefined ? [] : JSON.parse(readFileSync(join(testsDir, file), 'utf8'));

const allChecks = files.flatMap(file => readTestSets(file).flatMap(testSet => testSet.checks));

describe.skipIf(testsDir === undefined)(`Zenlist's RCP-19 compliance tests at ${COMPLIANCE_TESTS_COMMIT.slice(0, 7)}`, () => {
  it('are the nine files, with 302 checks', () => {
    expect(files).toEqual([
      'basic.json',
      'booleans.json',
      'builtin-functions.json',
      'collections.json',
      'comments.json',
      'comparisons.json',
      'literals.json',
      'regex.json',
      'time.json'
    ]);
    expect(allChecks).toHaveLength(302);
  });

  it('every check parses, including the ones that expect an evaluation error', () => {
    expect(allChecks.filter(check => !parseValidationExpression(check.expr).ok)).toEqual([]);
  });

  it('every check makes the round trip to CEL and back to the same syntax tree', () => {
    allChecks.forEach(check => {
      expectRoundTrip(check.expr);
    });
  });
});
