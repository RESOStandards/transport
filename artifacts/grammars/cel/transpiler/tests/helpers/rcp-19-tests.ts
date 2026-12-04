/**
 * Reads the RCP-19 test file. Its format is described in tests/fixtures/rcp-19/README.md.
 */

import { readFileSync } from 'node:fs';
import { packagePath } from './paths.js';

interface ReadState {
  readonly expressions: ReadonlyArray<string>;
  /** The lines of the open multi-line block, or undefined outside a block. */
  readonly block: ReadonlyArray<string> | undefined;
}

const DOUBLED_QUOTE = '""';
const QUOTE = '"';

// A blank line opens a block, and the next blank line closes it. The block is one expression in which
// each double quote is written twice. Every other line is one expression as written.
const readLine = (state: ReadState, line: string): ReadState => {
  const blank = line.trim() === '';
  if (state.block === undefined) return blank ? { ...state, block: [] } : { ...state, expressions: [...state.expressions, line] };
  if (!blank) return { ...state, block: [...state.block, line] };
  return { expressions: [...state.expressions, state.block.join('\n').replaceAll(DOUBLED_QUOTE, QUOTE)], block: undefined };
};

export const readRcp19Tests = (): ReadonlyArray<string> => {
  const text = readFileSync(packagePath('tests', 'fixtures', 'rcp-19', 'tests.txt'), 'utf8');
  // The file ends with a line break, which leaves one empty string after the last line.
  const lines = text.replace(/\n$/, '').split('\n');
  return lines.reduce(readLine, { expressions: [], block: undefined }).expressions;
};
