import { describe, expect, it } from 'vitest';
import {
  BINARY_OPERATORS,
  type BinaryOperator,
  COLLECTION_OPERATORS,
  type Expression,
  SPECIAL_VALUE_NAMES,
  isLiteral,
  parseCel,
  parseValidationExpression,
  printCel,
  printValidationExpression
} from '../src/index.js';

// The mapping has no holes if every syntax tree a Validation Expression can produce is written and
// read back unchanged in both languages. The tests above check the documented rows and the published
// test files. This one builds trees that nobody wrote by hand, from every node kind and from the
// awkward names and strings, and checks each of them in both languages.

const TREE_COUNT = 2000;
const MAX_DEPTH = 4;
const SEED = 20231204;

const FIELD_NAMES = [
  'a',
  'ListPrice',
  'ZL_Local_Field',
  'x1',
  'Null',
  'True',
  'in',
  'true',
  'null',
  'type',
  'size',
  'map',
  'function',
  'ISO_DATE',
  'LASTNAME'
];
const FUNCTION_NAMES = ['foo', 'BOOL', 'IIF', 'MATCH', 'in', 'has', 'size', 'timestamp', 'contains', 'concat', 'last'];
const STRINGS = ['', 'abc', "it's", 'say "hi"', 'both \' and "', 'a\\b', '\\\\', 'line\nbreak\r', '2023-12-04', '☂ 😀', ' '];
const INTEGERS = ['0', '7', '-7', '007', '-0', '123456789012345678901234567890'];
const DECIMALS = ['1.5', '-0.50', '0.0', '3.14159'];
const DATES = ['2023-12-04', '1999-01-31'];
const TIMESTAMPS = ['2023-12-04T06:12:24.00Z', '2023-12-04T06:12:24Z', '2023-12-04T23:59:59.5-07:00', '2023-12-04T00:00:00+12:30'];

// A small seeded generator, so that a failure can be reproduced. Its state is local to the closure.
const createRandom = (seed: number): ((bound: number) => number) => {
  const state = { value: seed };
  return bound => {
    // The constants of the Numerical Recipes linear congruential generator.
    state.value = (Math.imul(state.value, 1664525) + 1013904223) >>> 0;
    return state.value % bound;
  };
};

const createTreeBuilder = (random: (bound: number) => number): ((depth: number) => Expression) => {
  const pick = <T>(items: ReadonlyArray<T>): T => items[random(items.length)]!;
  const several = (count: number, depth: number): ReadonlyArray<Expression> => Array.from({ length: count }, () => build(depth));

  const leaf = (): Expression => {
    const kinds = [
      (): Expression => ({ kind: 'field', name: pick(FIELD_NAMES), last: random(4) === 0 }),
      (): Expression => ({ kind: 'special', name: pick(SPECIAL_VALUE_NAMES) }),
      (): Expression => ({ kind: 'boolean', value: random(2) === 0 }),
      (): Expression => ({ kind: 'string', value: pick(STRINGS) }),
      (): Expression => ({ kind: 'integer', value: pick(INTEGERS) }),
      (): Expression => ({ kind: 'decimal', value: pick(DECIMALS) }),
      (): Expression => ({ kind: 'date', value: pick(DATES) }),
      (): Expression => ({ kind: 'timestamp', value: pick(TIMESTAMPS) }),
      (): Expression => ({ kind: 'list', items: [] })
    ];
    return pick(kinds)();
  };

  // The list side of .IN. and .CONTAINS. never holds a bare literal: the parser reads one as a list.
  const listSide = (depth: number): Expression => {
    const operand = build(depth);
    return isLiteral(operand) ? { kind: 'list', items: [operand] } : operand;
  };

  const binary = (operator: BinaryOperator, depth: number): Expression => {
    if (operator === 'in') return { kind: 'binary', operator, left: build(depth), right: listSide(depth) };
    if (operator === 'contains') return { kind: 'binary', operator, left: listSide(depth), right: build(depth) };
    return { kind: 'binary', operator, left: build(depth), right: build(depth) };
  };

  const build = (depth: number): Expression => {
    if (depth === 0) return leaf();
    const next = depth - 1;
    const kinds = [
      leaf,
      (): Expression => binary(pick(BINARY_OPERATORS), next),
      (): Expression => binary(pick(BINARY_OPERATORS), next),
      (): Expression => ({ kind: 'not', operand: build(next) }),
      (): Expression => ({ kind: 'list', items: several(random(4), next) }),
      (): Expression => ({ kind: 'set', items: several(random(4), next) }),
      // UNION, INTERSECTION and DIFFERENCE take no arguments or at least two.
      (): Expression => ({ kind: 'collection', operator: pick(COLLECTION_OPERATORS), arguments: several(pick([0, 2, 3]), next) }),
      (): Expression => ({ kind: 'call', name: pick(FUNCTION_NAMES), arguments: several(random(4), next) }),
      (): Expression => ({ kind: 'call', name: 'IIF', arguments: several(3, next) })
    ];
    return pick(kinds)();
  };

  return build;
};

const build = createTreeBuilder(createRandom(SEED));
const trees = Array.from({ length: TREE_COUNT }, (_, index) => build(index % (MAX_DEPTH + 1)));

describe(`${TREE_COUNT} generated syntax trees`, () => {
  it('cover every kind of node and every binary operator', () => {
    const collect = (node: Expression): ReadonlyArray<string> => {
      if (node.kind === 'binary') return [node.kind, node.operator, ...collect(node.left), ...collect(node.right)];
      if (node.kind === 'not') return [node.kind, ...collect(node.operand)];
      if (node.kind === 'list' || node.kind === 'set') return [node.kind, ...node.items.flatMap(collect)];
      if (node.kind === 'collection' || node.kind === 'call') return [node.kind, ...node.arguments.flatMap(collect)];
      return [node.kind];
    };
    const seen = new Set(trees.flatMap(collect));
    const expected = [
      'field',
      'special',
      'boolean',
      'string',
      'integer',
      'decimal',
      'date',
      'timestamp',
      'list',
      'set',
      'collection',
      'call',
      'not',
      'binary',
      ...BINARY_OPERATORS
    ];
    expect(expected.filter(name => !seen.has(name))).toEqual([]);
  });

  it('are each written as a Validation Expression that parses back into the same tree', () => {
    const failures = trees
      .map(tree => ({ tree, text: printValidationExpression(tree) }))
      .filter(({ tree, text }) => JSON.stringify(parseValidationExpression(text)) !== JSON.stringify({ ok: true, ast: tree }));
    expect(failures.slice(0, 3)).toEqual([]);
  });

  it('are each written as CEL that parses back into the same tree', () => {
    const failures = trees
      .map(tree => ({ tree, text: printCel(tree) }))
      .filter(({ tree, text }) => JSON.stringify(parseCel(text)) !== JSON.stringify({ ok: true, ast: tree }));
    expect(failures.slice(0, 3)).toEqual([]);
  });

  it('give the same CEL after a trip through a Validation Expression, and the reverse', () => {
    const drifted = trees.filter(tree => {
      const viaVe = parseValidationExpression(printValidationExpression(tree));
      const viaCel = parseCel(printCel(tree));
      return (
        !viaVe.ok ||
        !viaCel.ok ||
        printCel(viaVe.ast) !== printCel(tree) ||
        printValidationExpression(viaCel.ast) !== printValidationExpression(tree)
      );
    });
    expect(drifted.slice(0, 3)).toEqual([]);
  });
});
