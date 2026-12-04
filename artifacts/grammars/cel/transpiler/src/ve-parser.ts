/**
 * Reads a Validation Expression into the normalized syntax tree.
 */

import { CharStream, CommonTokenStream, TerminalNode } from 'antlr4ng';
import {
  type BinaryOperator,
  COLLECTION_OPERATORS,
  type CollectionOperator,
  type Expression,
  SPECIAL_VALUE_NAMES,
  type SpecialValueName,
  isLiteral
} from './ast.js';
import { LANGUAGE_VE, type ParseResult } from './errors.js';
import { ValidationExpressionLexer } from './generated/ve/ValidationExpressionLexer.js';
import {
  type AndExpContext,
  type AtomExpContext,
  type CmpExpContext,
  type CntExpContext,
  type CollectionExpContext,
  type EqExpContext,
  type ExpContext,
  type FieldNameContext,
  type FuncExpContext,
  type ListContext,
  type NotExpContext,
  type OrExpContext,
  type ProdExpContext,
  type SpecValueContext,
  type SumExpContext,
  type TimeValueContext,
  ValidationExpressionParser,
  type ValueContext
} from './generated/ve/ValidationExpressionParser.js';
import { decodeVeDate, decodeVeString, decodeVeTimestamp } from './literals.js';
import { createSyntaxErrorCollector } from './syntax.js';

const SPECIAL_TRUE = 'TRUE';
const SPECIAL_FALSE = 'FALSE';
const NEGATIVE_SIGN = '-';

const SUM_OPERATORS: Readonly<Record<number, BinaryOperator>> = {
  [ValidationExpressionParser.PLUS]: 'add',
  [ValidationExpressionParser.MINUS]: 'subtract',
  [ValidationExpressionParser.CONCAT]: 'concat'
};

const PRODUCT_OPERATORS: Readonly<Record<number, BinaryOperator>> = {
  [ValidationExpressionParser.ASTERISK]: 'multiply',
  [ValidationExpressionParser.SLASH]: 'divide',
  [ValidationExpressionParser.MOD]: 'mod'
};

const binary = (operator: BinaryOperator, left: Expression, right: Expression): Expression => ({ kind: 'binary', operator, left, right });

const isSpecialValueName = (name: string): name is SpecialValueName => SPECIAL_VALUE_NAMES.some(special => special === name);

const isCollectionOperator = (name: string): name is CollectionOperator => COLLECTION_OPERATORS.some(operator => operator === name);

/**
 * The one-item list rule. RETS 1.9 read a single value on the list side of `.IN.` or `.CONTAINS.` as a
 * list of one item, so `Status .IN. ('Active')` tests membership in a list that holds 'Active'. A
 * literal there becomes a one-item list. Anything else is left as written, because only a literal is
 * known to be a single value when the expression is read.
 */
export const asListSide = (operand: Expression): Expression => (isLiteral(operand) ? { kind: 'list', items: [operand] } : operand);

// Reached only if the generated parser and this file disagree about the grammar.
const unreachable = (detail: string): never => {
  throw new Error(`Validation Expression parse tree is not what the grammar allows: ${detail}`);
};

// A chain such as `a + b - c` is a first operand followed by operator and operand pairs. The operators
// are the terminal nodes among the children, in order, and associate to the left.
const foldChain = (
  operands: ReadonlyArray<Expression>,
  context: SumExpContext | ProdExpContext,
  operators: Readonly<Record<number, BinaryOperator>>
): Expression => {
  const operatorTokens = context.children
    .filter((child): child is TerminalNode => child instanceof TerminalNode)
    .map(node => node.symbol.type);
  return operands
    .slice(1)
    .reduce((left, right, index) => binary(operators[operatorTokens[index]!] ?? unreachable('operator'), left, right), operands[0]!);
};

const convertField = (context: FieldNameContext): Expression => ({
  kind: 'field',
  name: context.fieldIdentifier().getText(),
  last: context.LAST() !== null
});

const convertSpecialValue = (context: SpecValueContext): Expression => {
  const name = context.specOp().getText();
  if (name === SPECIAL_TRUE || name === SPECIAL_FALSE) return { kind: 'boolean', value: name === SPECIAL_TRUE };
  return isSpecialValueName(name) ? { kind: 'special', name } : unreachable(`special value ${name}`);
};

const convertTime = (context: TimeValueContext): Expression => {
  const date = context.ISO_DATE();
  return date !== null
    ? { kind: 'date', value: decodeVeDate(date.getText()) }
    : { kind: 'timestamp', value: decodeVeTimestamp(context.ISO_TIMESTAMP()!.getText()) };
};

const signOf = (context: { MINUS: () => TerminalNode | null }): string => (context.MINUS() !== null ? NEGATIVE_SIGN : '');

const convertValue = (context: ValueContext): Expression => {
  const field = context.fieldName();
  if (field !== null) return convertField(field);
  const special = context.specValue();
  if (special !== null) return convertSpecialValue(special);
  const char = context.charValue();
  if (char !== null) return { kind: 'string', value: decodeVeString(char.getText()) };
  const int = context.intValue();
  if (int !== null) return { kind: 'integer', value: `${signOf(int)}${int.INTEGER().getText()}` };
  const float = context.floatValue();
  if (float !== null) return { kind: 'decimal', value: `${signOf(float)}${float.DECIMAL().getText()}` };
  return convertTime(context.timeValue()!);
};

const convertList = (context: ListContext): Expression => ({ kind: 'list', items: context.exp().map(convertExp) });

const convertFunction = (context: FuncExpContext): Expression => ({
  kind: 'call',
  name: context.func().getText(),
  arguments: context.param().map(param => convertExp(param.exp()))
});

const convertCollection = (context: CollectionExpContext): Expression => {
  const items = context.exp().map(convertExp);
  if (context.LIST() !== null) return { kind: 'list', items };
  if (context.SET() !== null) return { kind: 'set', items };
  const operator = context.getChild(0)!.getText();
  return isCollectionOperator(operator) ? { kind: 'collection', operator, arguments: items } : unreachable(`collection ${operator}`);
};

const convertAtom = (context: AtomExpContext): Expression => {
  // One parenthesized expression is grouping, so the parentheses leave no trace in the tree.
  const grouped = context.exp();
  if (grouped !== null) return convertExp(grouped);
  const list = context.list();
  if (list !== null) return convertList(list);
  const func = context.funcExp();
  if (func !== null) return convertFunction(func);
  const collection = context.collectionExp();
  if (collection !== null) return convertCollection(collection);
  return convertValue(context.value()!);
};

const convertProduct = (context: ProdExpContext): Expression => foldChain(context.atomExp().map(convertAtom), context, PRODUCT_OPERATORS);

const convertSum = (context: SumExpContext): Expression => foldChain(context.prodExp().map(convertProduct), context, SUM_OPERATORS);

const convertContainment = (context: CntExpContext): Expression => {
  const [left, right] = context.sumExp().map(convertSum);
  if (right === undefined) return left!;
  // The list is the left operand of .CONTAINS. and the right operand of .IN.
  return context.CONTAINS() !== null ? binary('contains', asListSide(left!), right) : binary('in', left!, asListSide(right));
};

const comparisonOperator = (context: CmpExpContext): BinaryOperator => {
  if (context.LTE() !== null) return 'lte';
  if (context.GTE() !== null) return 'gte';
  return context.LT() !== null ? 'lt' : 'gt';
};

const convertComparison = (context: CmpExpContext): Expression => {
  const [left, right] = context.cntExp().map(convertContainment);
  return right === undefined ? left! : binary(comparisonOperator(context), left!, right);
};

const convertEquality = (context: EqExpContext): Expression => {
  const [left, right] = context.cmpExp().map(convertComparison);
  return right === undefined ? left! : binary(context.NE() !== null ? 'ne' : 'eq', left!, right);
};

const convertNot = (context: NotExpContext): Expression => {
  const negated = context.notExp();
  return negated !== null ? { kind: 'not', operand: convertNot(negated) } : convertEquality(context.eqExp()!);
};

const convertAnd = (context: AndExpContext): Expression =>
  context
    .notExp()
    .map(convertNot)
    .reduce((left, right) => binary('and', left, right));

const convertOr = (context: OrExpContext): Expression =>
  context
    .andExp()
    .map(convertAnd)
    .reduce((left, right) => binary('or', left, right));

// The conversion functions form a cycle: an expression contains atoms, and an atom can contain an
// expression. The functions above name this one before it is defined, and call it only afterward.
const convertExp = (context: ExpContext): Expression => convertOr(context.orExp());

/**
 * Parses a Validation Expression with the corrected RCP-19 grammar. Returns the normalized syntax
 * tree, or every syntax error with its position.
 */
export const parseValidationExpression = (text: string): ParseResult => {
  const collector = createSyntaxErrorCollector(text, LANGUAGE_VE);
  const lexer = new ValidationExpressionLexer(CharStream.fromString(text));
  lexer.removeErrorListeners();
  lexer.addErrorListener(collector.listener);
  const parser = new ValidationExpressionParser(new CommonTokenStream(lexer));
  parser.removeErrorListeners();
  parser.addErrorListener(collector.listener);
  const tree = parser.expression();
  const errors = collector.errors();
  return errors.length > 0 ? { ok: false, errors } : { ok: true, ast: convertExp(tree.exp()) };
};
