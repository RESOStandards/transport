/**
 * Running a generated lexer and parser and collecting their syntax errors as typed errors.
 */

import type { ANTLRErrorListener } from 'antlr4ng';
import { ERROR_SYNTAX, type Language, type TranspileError, positionAt } from './errors.js';

export interface SyntaxErrorCollector {
  readonly listener: ANTLRErrorListener;
  /** The errors reported so far. Read it after the parse has finished. */
  readonly errors: () => ReadonlyArray<TranspileError>;
}

/**
 * Creates the listener that the lexer and the parser of one parse report to. The list of errors is
 * local to that parse and is read through `errors`.
 */
export const createSyntaxErrorCollector = (text: string, language: Language): SyntaxErrorCollector => {
  const collected: TranspileError[] = [];
  const listener: ANTLRErrorListener = {
    syntaxError: (_recognizer, _offendingSymbol, line, charPositionInLine, message) => {
      collected.push({ code: ERROR_SYNTAX, language, message, position: positionAt(text, line, charPositionInLine) });
    },
    reportAmbiguity: () => undefined,
    reportAttemptingFullContext: () => undefined,
    reportContextSensitivity: () => undefined
  };
  return { listener, errors: () => collected };
};
