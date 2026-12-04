/**
 * Writes the normalized syntax tree as CEL.
 */

import type { BinaryNode, BinaryOperator, CallNode, Expression } from './ast.js';
import { encodeCelString } from './literals.js';
import { CEL_CONCAT, CEL_CONTAINS, CEL_ISO_DATE, CEL_LAST, CEL_SET, CEL_TIMESTAMP, VE_IIF, toCelName } from './names.js';

// The precedence levels of the CEL grammar, lowest first: the conditional, ||, &&, the relations,
// addition, multiplication, the unary operators and member access.
const LEVEL_CONDITIONAL = 0;
const LEVEL_OR = 1;
const LEVEL_AND = 2;
const LEVEL_RELATION = 3;
const LEVEL_ADDITION = 4;
const LEVEL_MULTIPLICATION = 5;
const LEVEL_UNARY = 6;
const LEVEL_MEMBER = 7;

const CONDITIONAL_ARITY = 3;

interface InfixSyntax {
  readonly symbol: string;
  readonly level: number;
}

// The operators CEL writes between their operands. The two that are missing here, contains and
// concat, have no CEL operator and are written as receiver-style calls.
const INFIX_OPERATORS: Readonly<Partial<Record<BinaryOperator, InfixSyntax>>> = {
  or: { symbol: '||', level: LEVEL_OR },
  and: { symbol: '&&', level: LEVEL_AND },
  eq: { symbol: '==', level: LEVEL_RELATION },
  ne: { symbol: '!=', level: LEVEL_RELATION },
  lt: { symbol: '<', level: LEVEL_RELATION },
  lte: { symbol: '<=', level: LEVEL_RELATION },
  gt: { symbol: '>', level: LEVEL_RELATION },
  gte: { symbol: '>=', level: LEVEL_RELATION },
  in: { symbol: 'in', level: LEVEL_RELATION },
  add: { symbol: '+', level: LEVEL_ADDITION },
  subtract: { symbol: '-', level: LEVEL_ADDITION },
  multiply: { symbol: '*', level: LEVEL_MULTIPLICATION },
  divide: { symbol: '/', level: LEVEL_MULTIPLICATION },
  mod: { symbol: '%', level: LEVEL_MULTIPLICATION }
};

const RECEIVER_FUNCTIONS: Readonly<Partial<Record<BinaryOperator, string>>> = {
  contains: CEL_CONTAINS,
  concat: CEL_CONCAT
};

const isConditional = (node: CallNode): boolean => node.name === VE_IIF && node.arguments.length === CONDITIONAL_ARITY;

const isNegativeNumber = (node: Expression): boolean => (node.kind === 'integer' || node.kind === 'decimal') && node.value.startsWith('-');

const levelOf = (node: Expression): number => {
  if (node.kind === 'binary') return INFIX_OPERATORS[node.operator]?.level ?? LEVEL_MEMBER;
  if (node.kind === 'not') return LEVEL_UNARY;
  if (node.kind === 'call' && isConditional(node)) return LEVEL_CONDITIONAL;
  // A minus sign in front of a member access would negate the whole access, so a negative number is
  // treated as a unary expression and gets parentheses where a member is expected.
  return isNegativeNumber(node) ? LEVEL_UNARY : LEVEL_MEMBER;
};

const printArguments = (items: ReadonlyArray<Expression>): string => items.map(item => printCel(item)).join(', ');

const printList = (items: ReadonlyArray<Expression>): string => `[${printArguments(items)}]`;

const printAtLevel = (node: Expression, minimumLevel: number): string => {
  const text = printCel(node);
  return levelOf(node) < minimumLevel ? `(${text})` : text;
};

const printBinary = (node: BinaryNode): string => {
  const infix = INFIX_OPERATORS[node.operator];
  if (infix !== undefined) {
    // Every CEL binary operator associates to the left.
    return `${printAtLevel(node.left, infix.level)} ${infix.symbol} ${printAtLevel(node.right, infix.level + 1)}`;
  }
  return `${printAtLevel(node.left, LEVEL_MEMBER)}.${RECEIVER_FUNCTIONS[node.operator]}(${printCel(node.right)})`;
};

const printCall = (node: CallNode): string => {
  if (isConditional(node)) {
    const [condition, whenTrue, whenFalse] = node.arguments;
    // The condition and the first branch are one level above the conditional. The last branch is not.
    return `${printAtLevel(condition!, LEVEL_OR)} ? ${printAtLevel(whenTrue!, LEVEL_OR)} : ${printAtLevel(whenFalse!, LEVEL_CONDITIONAL)}`;
  }
  return `${toCelName(node.name)}(${printArguments(node.arguments)})`;
};

/**
 * Writes the tree as CEL. Where CEL has the construct, the CEL form is used. Where it does not, the
 * output calls a function or reads a variable that the CEL environment has to declare. The list is in
 * doc/MAPPING.md, under "Environment".
 */
export const printCel = (node: Expression): string => {
  switch (node.kind) {
    case 'field':
      // A CEL function receives the value of its argument and not its name, so the last value of a
      // field is a field selection on the variable that holds the record before the change.
      return node.last ? `${CEL_LAST}.${toCelName(node.name)}` : toCelName(node.name);
    case 'special':
      return node.name;
    case 'boolean':
      return node.value ? 'true' : 'false';
    case 'string':
      return encodeCelString(node.value);
    case 'integer':
    case 'decimal':
      return node.value;
    case 'date':
      return `${CEL_ISO_DATE}(${encodeCelString(node.value)})`;
    case 'timestamp':
      return `${CEL_TIMESTAMP}(${encodeCelString(node.value)})`;
    case 'list':
      return printList(node.items);
    case 'set':
      return `${CEL_SET}(${printList(node.items)})`;
    case 'collection':
      return `${node.operator}(${printList(node.arguments)})`;
    case 'call':
      return printCall(node);
    case 'not':
      // Two logical NOTs in a row need no parentheses in CEL.
      return `!${node.operand.kind === 'not' ? printCel(node.operand) : printAtLevel(node.operand, LEVEL_MEMBER)}`;
    case 'binary':
      return printBinary(node);
  }
};
