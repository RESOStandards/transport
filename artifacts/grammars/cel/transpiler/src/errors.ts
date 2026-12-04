import type { Expression } from './ast.js';

export const LANGUAGE_VE = 've';
export const LANGUAGE_CEL = 'cel';

export type Language = typeof LANGUAGE_VE | typeof LANGUAGE_CEL;

/** The input is not a sentence of its grammar. */
export const ERROR_SYNTAX = 'syntax-error';

/** The input is valid CEL, but it has no Validation Expression form. */
export const ERROR_NOT_EXPRESSIBLE = 'not-expressible';

export type TranspileErrorCode = typeof ERROR_SYNTAX | typeof ERROR_NOT_EXPRESSIBLE;

/** A place in the input. `line` and `column` start at 1, and `offset` starts at 0. */
export interface Position {
  readonly line: number;
  readonly column: number;
  readonly offset: number;
}

export interface TranspileError {
  readonly code: TranspileErrorCode;
  /** The language of the input the error was found in. */
  readonly language: Language;
  readonly message: string;
  readonly position: Position;
}

export interface ParseSuccess {
  readonly ok: true;
  readonly ast: Expression;
}

export interface TranspileSuccess {
  readonly ok: true;
  /** The expression in the target language. */
  readonly output: string;
  /** The normalized syntax tree that the input and the output share. */
  readonly ast: Expression;
}

export interface Failure {
  readonly ok: false;
  readonly errors: ReadonlyArray<TranspileError>;
}

export type ParseResult = ParseSuccess | Failure;

export type TranspileResult = TranspileSuccess | Failure;

/** Converts the line and zero-based column that the parser runtime reports into a position. */
export const positionAt = (text: string, line: number, zeroBasedColumn: number): Position => {
  const offsetOfLine = text
    .split('\n')
    .slice(0, line - 1)
    .reduce((total, lineText) => total + lineText.length + 1, 0);
  return { line, column: zeroBasedColumn + 1, offset: offsetOfLine + zeroBasedColumn };
};
