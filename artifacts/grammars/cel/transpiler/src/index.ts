/**
 * RESO Validation Expressions (RCP-19) and the Common Expression Language (CEL).
 *
 * `veToCel` and `celToVe` are the two directions of the transpiler. Both are pure: they take text
 * and return either the output or typed errors with positions, and they never throw on bad input.
 */

import { parseCel } from './cel-parser.js';
import { printCel } from './cel-printer.js';
import type { TranspileResult } from './errors.js';
import { parseValidationExpression } from './ve-parser.js';
import { printValidationExpression } from './ve-printer.js';

export type {
  BinaryNode,
  BinaryOperator,
  BooleanNode,
  CallNode,
  CollectionOperationNode,
  CollectionOperator,
  DateNode,
  DecimalNode,
  Expression,
  FieldNode,
  IntegerNode,
  ListNode,
  LiteralNode,
  NotNode,
  SetNode,
  SpecialValueName,
  SpecialValueNode,
  StringNode,
  TimestampNode
} from './ast.js';
export { BINARY_OPERATORS, COLLECTION_OPERATORS, SPECIAL_VALUE_NAMES, isLiteral } from './ast.js';
export type {
  Failure,
  Language,
  ParseResult,
  ParseSuccess,
  Position,
  TranspileError,
  TranspileErrorCode,
  TranspileResult,
  TranspileSuccess
} from './errors.js';
export { ERROR_NOT_EXPRESSIBLE, ERROR_SYNTAX, LANGUAGE_CEL, LANGUAGE_VE } from './errors.js';
export { CEL_DECLARED_NAMES, VE_RESERVED_WORDS } from './names.js';
export { parseCel, parseValidationExpression, printCel, printValidationExpression };

/**
 * Translates a Validation Expression to CEL. Every expression the corrected RCP-19 grammar parses
 * has a CEL form, so the only errors are syntax errors in the input.
 */
export const veToCel = (text: string): TranspileResult => {
  const parsed = parseValidationExpression(text);
  return parsed.ok ? { ok: true, output: printCel(parsed.ast), ast: parsed.ast } : parsed;
};

/**
 * Translates CEL to a Validation Expression. It accepts the CEL that `veToCel` writes and the
 * functions and variables of the environment in doc/MAPPING.md. Other CEL returns a "not
 * expressible as a Validation Expression" error for each construct that has no such form.
 */
export const celToVe = (text: string): TranspileResult => {
  const parsed = parseCel(text);
  return parsed.ok ? { ok: true, output: printValidationExpression(parsed.ast), ast: parsed.ast } : parsed;
};
