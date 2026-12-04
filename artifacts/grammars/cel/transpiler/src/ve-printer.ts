/**
 * Writes the normalized syntax tree as a Validation Expression.
 */

import type { BinaryNode, BinaryOperator, Expression } from './ast.js';
import { encodeVeDate, encodeVeString, encodeVeTimestamp } from './literals.js';

// The precedence levels of the grammar, lowest first: orExp, andExp, notExp, eqExp, cmpExp, cntExp,
// sumExp, prodExp and atomExp.
const LEVEL_OR = 1;
const LEVEL_AND = 2;
const LEVEL_NOT = 3;
const LEVEL_EQUALITY = 4;
const LEVEL_COMPARISON = 5;
const LEVEL_CONTAINMENT = 6;
const LEVEL_SUM = 7;
const LEVEL_PRODUCT = 8;
const LEVEL_ATOM = 9;

interface OperatorSyntax {
  readonly symbol: string;
  readonly level: number;
  /** True for the levels the grammar writes as a chain, such as `a + b + c`. The others take two operands only. */
  readonly chains: boolean;
}

const OPERATORS: Readonly<Record<BinaryOperator, OperatorSyntax>> = {
  or: { symbol: '.OR.', level: LEVEL_OR, chains: true },
  and: { symbol: '.AND.', level: LEVEL_AND, chains: true },
  eq: { symbol: '=', level: LEVEL_EQUALITY, chains: false },
  ne: { symbol: '!=', level: LEVEL_EQUALITY, chains: false },
  lt: { symbol: '<', level: LEVEL_COMPARISON, chains: false },
  lte: { symbol: '<=', level: LEVEL_COMPARISON, chains: false },
  gt: { symbol: '>', level: LEVEL_COMPARISON, chains: false },
  gte: { symbol: '>=', level: LEVEL_COMPARISON, chains: false },
  contains: { symbol: '.CONTAINS.', level: LEVEL_CONTAINMENT, chains: false },
  in: { symbol: '.IN.', level: LEVEL_CONTAINMENT, chains: false },
  add: { symbol: '+', level: LEVEL_SUM, chains: true },
  subtract: { symbol: '-', level: LEVEL_SUM, chains: true },
  concat: { symbol: '|', level: LEVEL_SUM, chains: true },
  multiply: { symbol: '*', level: LEVEL_PRODUCT, chains: true },
  divide: { symbol: '/', level: LEVEL_PRODUCT, chains: true },
  mod: { symbol: '.MOD.', level: LEVEL_PRODUCT, chains: true }
};

const levelOf = (node: Expression): number => {
  if (node.kind === 'binary') return OPERATORS[node.operator].level;
  return node.kind === 'not' ? LEVEL_NOT : LEVEL_ATOM;
};

const printArguments = (items: ReadonlyArray<Expression>): string => items.map(item => printValidationExpression(item)).join(', ');

// Writes a node where the grammar expects at least the given level, in parentheses when it binds more
// loosely. One parenthesized expression is always grouping, so adding parentheses never makes a list.
const printAtLevel = (node: Expression, minimumLevel: number): string => {
  const text = printValidationExpression(node);
  return levelOf(node) < minimumLevel ? `(${text})` : text;
};

const printBinary = (node: BinaryNode): string => {
  const { symbol, level, chains } = OPERATORS[node.operator];
  // A chain associates to the left, so only its right operand needs the next level up.
  const left = printAtLevel(node.left, chains ? level : level + 1);
  const right = printAtLevel(node.right, level + 1);
  return `${left} ${symbol} ${right}`;
};

/**
 * Writes the tree as a Validation Expression that the corrected RCP-19 grammar parses back into the
 * same tree. Every list is written as `LIST(...)`, the form the grammar recommends, so a one-item
 * list is never written as `(x)`.
 */
export const printValidationExpression = (node: Expression): string => {
  switch (node.kind) {
    case 'field':
      return node.last ? `LAST ${node.name}` : node.name;
    case 'special':
      return `.${node.name}.`;
    case 'boolean':
      return node.value ? '.TRUE.' : '.FALSE.';
    case 'string':
      return encodeVeString(node.value);
    case 'integer':
    case 'decimal':
      return node.value;
    case 'date':
      return encodeVeDate(node.value);
    case 'timestamp':
      return encodeVeTimestamp(node.value);
    case 'list':
      return `LIST(${printArguments(node.items)})`;
    case 'set':
      return `SET(${printArguments(node.items)})`;
    case 'collection':
      return `${node.operator}(${printArguments(node.arguments)})`;
    case 'call':
      return `${node.name}(${printArguments(node.arguments)})`;
    case 'not':
      return `.NOT. ${printAtLevel(node.operand, LEVEL_NOT)}`;
    case 'binary':
      return printBinary(node);
  }
};
