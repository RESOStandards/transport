/**
 * Reads CEL into the normalized syntax tree.
 *
 * Only the CEL that has a Validation Expression form is accepted: what `veToCel` writes, and the
 * functions and variables of the environment in doc/MAPPING.md. Any other CEL is valid CEL that a
 * Validation Expression cannot say, and it is reported as "not expressible" with its position.
 */

import { CharStream, CommonTokenStream, ParserRuleContext, type Token } from 'antlr4ng';
import {
  type BinaryOperator,
  COLLECTION_OPERATORS,
  type CollectionOperator,
  type Expression,
  SPECIAL_VALUE_NAMES,
  type SpecialValueName,
  isLiteral
} from './ast.js';
import { ERROR_NOT_EXPRESSIBLE, type Failure, LANGUAGE_CEL, type ParseResult, type ParseSuccess, type TranspileError } from './errors.js';
import { CELLexer } from './generated/cel/CELLexer.js';
import {
  BoolFalseContext,
  BoolTrueContext,
  CELParser,
  type CalcContext,
  type ConditionalAndContext,
  type ConditionalOrContext,
  ConstantLiteralContext,
  CreateListContext,
  DoubleContext,
  type ExprContext,
  GlobalCallContext,
  IdentContext,
  IndexContext,
  IntContext,
  type LiteralContext,
  LogicalNotContext,
  MemberCallContext,
  type MemberContext,
  MemberExprContext,
  NegateContext,
  NestedContext,
  type PrimaryContext,
  PrimaryExprContext,
  type RelationContext,
  SelectContext,
  SimpleIdentifierContext,
  StringContext,
  type UnaryContext
} from './generated/cel/CELParser.js';
import { DATE_PATTERN, TIMESTAMP_PATTERN, decodeCelString } from './literals.js';
import {
  CEL_CONCAT,
  CEL_CONTAINS,
  CEL_DECLARED_NAMES,
  CEL_ISO_DATE,
  CEL_LAST,
  CEL_SET,
  CEL_TIMESTAMP,
  VE_ALPHANUM_PATTERN,
  VE_FIELD_NAME_PATTERN,
  VE_IIF,
  VE_MATCH,
  VE_RESERVED_WORDS,
  fromEscapedCelName
} from './names.js';
import { createSyntaxErrorCollector } from './syntax.js';

const NOT_EXPRESSIBLE = 'not expressible as a Validation Expression';
const NEGATIVE_SIGN = '-';
const DECIMAL_PATTERN = /^\d+\.\d+$/;
const INTEGER_PATTERN = /^\d+$/;

const RELATION_OPERATORS: Readonly<Record<number, BinaryOperator>> = {
  [CELParser.LESS]: 'lt',
  [CELParser.LESS_EQUALS]: 'lte',
  [CELParser.GREATER_EQUALS]: 'gte',
  [CELParser.GREATER]: 'gt',
  [CELParser.EQUALS]: 'eq',
  [CELParser.NOT_EQUALS]: 'ne',
  [CELParser.IN]: 'in'
};

const CALC_OPERATORS: Readonly<Record<number, BinaryOperator>> = {
  [CELParser.STAR]: 'multiply',
  [CELParser.SLASH]: 'divide',
  [CELParser.PERCENT]: 'mod',
  [CELParser.PLUS]: 'add',
  [CELParser.MINUS]: 'subtract'
};

const RECEIVER_OPERATORS: Readonly<Record<string, BinaryOperator>> = {
  [CEL_CONTAINS]: 'contains',
  [CEL_CONCAT]: 'concat'
};

const success = (ast: Expression): ParseSuccess => ({ ok: true, ast });

// Builds the "not expressible" error for a construct, at the position of its first token.
const notExpressible = (at: ParserRuleContext | Token, what: string): Failure => {
  const token = at instanceof ParserRuleContext ? at.start : at;
  const error: TranspileError = {
    code: ERROR_NOT_EXPRESSIBLE,
    language: LANGUAGE_CEL,
    message: `${what} is ${NOT_EXPRESSIBLE}`,
    position: { line: token?.line ?? 1, column: (token?.column ?? 0) + 1, offset: token?.start ?? 0 }
  };
  return { ok: false, errors: [error] };
};

// Combines the results of several operands. If any failed, every error is kept, so one pass over the
// input reports all the constructs that cannot be expressed.
const combine = (results: ReadonlyArray<ParseResult>, build: (operands: ReadonlyArray<Expression>) => ParseResult): ParseResult => {
  const errors = results.flatMap(result => (result.ok ? [] : result.errors));
  return errors.length > 0 ? { ok: false, errors } : build(results.flatMap(result => (result.ok ? [result.ast] : [])));
};

const binary = (operator: BinaryOperator, left: Expression, right: Expression): Expression => ({ kind: 'binary', operator, left, right });

const isSpecialValueName = (name: string): name is SpecialValueName => SPECIAL_VALUE_NAMES.some(special => special === name);

const isCollectionOperator = (name: string): name is CollectionOperator => COLLECTION_OPERATORS.some(operator => operator === name);

const negate = (value: string): string =>
  value.startsWith(NEGATIVE_SIGN) ? value.slice(NEGATIVE_SIGN.length) : `${NEGATIVE_SIGN}${value}`;

// ---------------------------------------------------------------------------
// Literals
// ---------------------------------------------------------------------------

const convertLiteral = (context: LiteralContext): ParseResult => {
  const text = context.getText();
  if (context instanceof BoolTrueContext) return success({ kind: 'boolean', value: true });
  if (context instanceof BoolFalseContext) return success({ kind: 'boolean', value: false });
  if (context instanceof StringContext) {
    const value = decodeCelString(text);
    return value === undefined
      ? notExpressible(context, `The string ${text}, which has an escape that is not a Unicode character,`)
      : success({ kind: 'string', value });
  }
  if (context instanceof IntContext) {
    const digits = context._tok?.text ?? '';
    return INTEGER_PATTERN.test(digits)
      ? success({ kind: 'integer', value: text })
      : notExpressible(context, `The hexadecimal integer ${text}`);
  }
  if (context instanceof DoubleContext) {
    const digits = context._tok?.text ?? '';
    return DECIMAL_PATTERN.test(digits)
      ? success({ kind: 'decimal', value: text })
      : notExpressible(context, `The number ${text}, which is not written as digits, a dot and digits,`);
  }
  // What remains is an unsigned integer, a bytes literal or null.
  return notExpressible(context, `The literal ${text}`);
};

// ---------------------------------------------------------------------------
// Names
// ---------------------------------------------------------------------------

// Reads a CEL name as a field name. `at` is the construct to report if the name cannot be a field.
const convertFieldName = (at: ParserRuleContext, name: string, last: boolean): ParseResult => {
  const escaped = fromEscapedCelName(name);
  if (escaped !== undefined) return success({ kind: 'field', name: escaped, last });
  if (VE_RESERVED_WORDS.has(name)) return notExpressible(at, `The name ${name}, a Validation Expression reserved word,`);
  if (CEL_DECLARED_NAMES.has(name)) return notExpressible(at, `The CEL name ${name}`);
  return VE_FIELD_NAME_PATTERN.test(name)
    ? success({ kind: 'field', name, last })
    : notExpressible(at, `The name ${name}, which does not start with a letter,`);
};

// Reads a CEL identifier that is used as a value: a special value, or a field.
const convertIdentifier = (context: IdentContext): ParseResult => {
  const name = context.IDENTIFIER().getText();
  if (context._leadingDot) return notExpressible(context, `The root-qualified name .${name}`);
  return isSpecialValueName(name) ? success({ kind: 'special', name }) : convertFieldName(context, name, false);
};

// The one field selection with a Validation Expression form is LAST.Field, the last value of a field.
const convertSelection = (context: SelectContext): ParseResult => {
  const selector = context.escapeIdent();
  const receiver = context.member();
  const primary = receiver instanceof PrimaryExprContext ? receiver.primary() : undefined;
  const selectsFromLast = primary instanceof IdentContext && !primary._leadingDot && primary.IDENTIFIER().getText() === CEL_LAST;
  return selectsFromLast && !context._opt && selector instanceof SimpleIdentifierContext
    ? convertFieldName(context, selector.getText(), true)
    : notExpressible(context._op ?? context, `Field selection (.${selector.getText()}) on anything but ${CEL_LAST}`);
};

// ---------------------------------------------------------------------------
// Calls
// ---------------------------------------------------------------------------

// SET, UNION, INTERSECTION and DIFFERENCE take one argument, a list literal that holds their items.
const listArgument = (operands: ReadonlyArray<Expression>): ReadonlyArray<Expression> | undefined => {
  const [list] = operands;
  return operands.length === 1 && list?.kind === 'list' ? list.items : undefined;
};

const convertSet = (context: GlobalCallContext, operands: ReadonlyArray<Expression>): ParseResult => {
  const items = listArgument(operands);
  return items !== undefined ? success({ kind: 'set', items }) : notExpressible(context, `${CEL_SET} of anything but one list literal`);
};

const convertCollection = (context: GlobalCallContext, operator: CollectionOperator, operands: ReadonlyArray<Expression>): ParseResult => {
  const items = listArgument(operands);
  // The grammar gives these operators no arguments or at least two.
  return items !== undefined && items.length !== 1
    ? success({ kind: 'collection', operator, arguments: items })
    : notExpressible(context, `${operator} of anything but one list literal with no items or at least two`);
};

const convertTemporal = (
  context: GlobalCallContext,
  functionName: string,
  kind: 'date' | 'timestamp',
  pattern: RegExp,
  operands: ReadonlyArray<Expression>
): ParseResult => {
  const [value] = operands;
  return operands.length === 1 && value?.kind === 'string' && pattern.test(value.value)
    ? success({ kind, value: value.value })
    : notExpressible(context, `${functionName} of anything but one ${kind} string in the form the grammar reads`);
};

// Reads a CEL function name as a Validation Expression function name.
const convertFunctionName = (context: GlobalCallContext, name: string, operands: ReadonlyArray<Expression>): ParseResult => {
  if (name === VE_IIF || name === VE_MATCH) return success({ kind: 'call', name, arguments: operands });
  const escaped = fromEscapedCelName(name);
  if (escaped !== undefined && VE_ALPHANUM_PATTERN.test(escaped)) return success({ kind: 'call', name: escaped, arguments: operands });
  if (VE_RESERVED_WORDS.has(name)) return notExpressible(context, `A function named ${name}, a Validation Expression reserved word,`);
  if (CEL_DECLARED_NAMES.has(name)) return notExpressible(context, `The CEL function ${name}`);
  return VE_ALPHANUM_PATTERN.test(name)
    ? success({ kind: 'call', name, arguments: operands })
    : notExpressible(context, `A function named ${name}, which is not letters and digits starting with a letter,`);
};

const convertGlobalCall = (context: GlobalCallContext): ParseResult => {
  const name = context.IDENTIFIER().getText();
  if (context._leadingDot) return notExpressible(context, `The root-qualified function .${name}`);
  const argumentResults = (context.exprList()?.expr() ?? []).map(convertExpr);
  return combine(argumentResults, operands => {
    if (name === CEL_SET) return convertSet(context, operands);
    if (isCollectionOperator(name)) return convertCollection(context, name, operands);
    if (name === CEL_ISO_DATE) return convertTemporal(context, name, 'date', DATE_PATTERN, operands);
    if (name === CEL_TIMESTAMP) return convertTemporal(context, name, 'timestamp', TIMESTAMP_PATTERN, operands);
    return convertFunctionName(context, name, operands);
  });
};

const convertList = (context: CreateListContext): ParseResult => {
  const elements = context.listInit()?.optExpr() ?? [];
  const optional = elements.find(element => element._opt);
  if (optional !== undefined) return notExpressible(optional, 'An optional list element');
  return combine(
    elements.map(element => convertExpr(element.expr())),
    items => success({ kind: 'list', items })
  );
};

// ---------------------------------------------------------------------------
// Expressions, from the tightest binding to the loosest
// ---------------------------------------------------------------------------

const convertPrimary = (context: PrimaryContext): ParseResult => {
  if (context instanceof IdentContext) return convertIdentifier(context);
  if (context instanceof GlobalCallContext) return convertGlobalCall(context);
  if (context instanceof NestedContext) return convertExpr(context.expr());
  if (context instanceof CreateListContext) return convertList(context);
  if (context instanceof ConstantLiteralContext) return convertLiteral(context.literal());
  // What remains is a map or a message.
  return notExpressible(context, 'A map or message literal');
};

const convertReceiverCall = (context: MemberCallContext): ParseResult => {
  const name = context.IDENTIFIER().getText();
  const operator = RECEIVER_OPERATORS[name];
  const argumentContexts = context.exprList()?.expr() ?? [];
  if (operator === undefined || argumentContexts.length !== 1) {
    return notExpressible(
      context._id ?? context,
      `The receiver-style call .${name}(), other than .${CEL_CONTAINS}() and .${CEL_CONCAT}() with one argument,`
    );
  }
  return combine([convertMember(context.member()), convertExpr(argumentContexts[0]!)], ([receiver, argument]) =>
    // The receiver of contains is the list side. veToCel never writes a literal there, because a
    // literal on the list side is read as a one-item list.
    operator === 'contains' && isLiteral(receiver!)
      ? notExpressible(context, `A literal as the receiver of .${CEL_CONTAINS}(), where a list is expected,`)
      : success(binary(operator, receiver!, argument!))
  );
};

const convertMember = (context: MemberContext): ParseResult => {
  if (context instanceof PrimaryExprContext) return convertPrimary(context.primary());
  if (context instanceof MemberCallContext) return convertReceiverCall(context);
  if (context instanceof SelectContext) return convertSelection(context);
  if (context instanceof IndexContext) return notExpressible(context._op ?? context, 'Indexing with []');
  return notExpressible(context, 'This member expression');
};

const convertUnary = (context: UnaryContext): ParseResult => {
  if (context instanceof MemberExprContext) return convertMember(context.member());
  if (context instanceof LogicalNotContext) {
    return combine([convertMember(context.member())], ([operand]) =>
      success(context.EXCLAM().reduce<Expression>(negated => ({ kind: 'not', operand: negated }), operand!))
    );
  }
  if (context instanceof NegateContext) {
    return combine([convertMember(context.member())], ([operand]) =>
      // A Validation Expression has signed numbers and no negation operator.
      operand!.kind === 'integer' || operand!.kind === 'decimal'
        ? success({ kind: operand!.kind, value: context.MINUS().reduce(negate, operand!.value) })
        : notExpressible(context, 'Negation of anything but a number literal')
    );
  }
  return notExpressible(context, 'This unary expression');
};

const convertCalc = (context: CalcContext): ParseResult => {
  const unary = context.unary();
  if (unary !== null) return convertUnary(unary);
  const operator = CALC_OPERATORS[context._op?.type ?? -1];
  return combine(context.calc().map(convertCalc), ([left, right]) =>
    operator === undefined ? notExpressible(context, 'This arithmetic operator') : success(binary(operator, left!, right!))
  );
};

const convertRelation = (context: RelationContext): ParseResult => {
  const calc = context.calc();
  if (calc !== null) return convertCalc(calc);
  const operator = RELATION_OPERATORS[context._op?.type ?? -1];
  return combine(context.relation().map(convertRelation), ([left, right]) => {
    if (operator === undefined) return notExpressible(context, 'This relation');
    // The right operand of in is the list side. See convertReceiverCall.
    return operator === 'in' && isLiteral(right!)
      ? notExpressible(context._op ?? context, 'A literal on the right of in, where a list is expected,')
      : success(binary(operator, left!, right!));
  });
};

const convertAnd = (context: ConditionalAndContext): ParseResult =>
  combine(context.relation().map(convertRelation), operands => success(operands.reduce((left, right) => binary('and', left, right))));

const convertOr = (context: ConditionalOrContext): ParseResult =>
  combine(context.conditionalAnd().map(convertAnd), operands => success(operands.reduce((left, right) => binary('or', left, right))));

// The conversion functions form a cycle, as in the Validation Expression parser: the functions above
// name this one before it is defined, and call it only afterward.
const convertExpr = (context: ExprContext): ParseResult => {
  const [condition, whenTrue] = context.conditionalOr();
  const whenFalse = context.expr();
  if (whenTrue === undefined || whenFalse === null) return convertOr(condition!);
  // The conditional operator is the three-argument IIF.
  return combine([convertOr(condition!), convertOr(whenTrue), convertExpr(whenFalse)], operands =>
    success({ kind: 'call', name: VE_IIF, arguments: operands })
  );
};

/**
 * Parses CEL with the CEL grammar and reads it into the normalized syntax tree. Returns the tree,
 * the syntax errors, or one "not expressible" error for each construct that has no Validation
 * Expression form.
 */
export const parseCel = (text: string): ParseResult => {
  const collector = createSyntaxErrorCollector(text, LANGUAGE_CEL);
  const lexer = new CELLexer(CharStream.fromString(text));
  lexer.removeErrorListeners();
  lexer.addErrorListener(collector.listener);
  const parser = new CELParser(new CommonTokenStream(lexer));
  parser.removeErrorListeners();
  parser.addErrorListener(collector.listener);
  const tree = parser.start();
  const errors = collector.errors();
  return errors.length > 0 ? { ok: false, errors } : convertExpr(tree.expr());
};
