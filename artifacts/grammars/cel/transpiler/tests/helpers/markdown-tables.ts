/**
 * Reads the tables of a Markdown document, so that the tests can check every documented row against
 * the code and a document cannot drift from what it describes.
 */

import { readFileSync } from 'node:fs';

export interface MarkdownTable {
  /** The nearest heading above the table. */
  readonly heading: string;
  readonly header: ReadonlyArray<string>;
  readonly rows: ReadonlyArray<ReadonlyArray<string>>;
}

const HEADING_PATTERN = /^#{1,6}\s+(.*)$/;
const SEPARATOR_PATTERN = /^\|(?:\s*:?-+:?\s*\|)+$/;
const UNESCAPED_PIPE = /(?<!\\)\|/;

// Splits a table line into cells. A pipe inside a cell is written as a backslash and a pipe.
const cellsOf = (line: string): ReadonlyArray<string> =>
  line
    .trim()
    .replace(/^\|/, '')
    .replace(/\|$/, '')
    .split(UNESCAPED_PIPE)
    .map(cell => cell.trim().replaceAll('\\|', '|'));

/** Returns the text inside a cell that is one code span, such as `` `A + B` ``. */
export const codeOf = (cell: string): string => {
  const match = /^`(.*)`$/s.exec(cell);
  if (match === null) throw new Error(`Expected a cell with one code span, found: ${cell}`);
  return match[1]!;
};

export const readMarkdownTables = (path: string): ReadonlyArray<MarkdownTable> => {
  const lines = readFileSync(path, 'utf8').split('\n');
  return lines.flatMap((line, index) => {
    // A table starts at a line that is followed by a separator line.
    if (!line.startsWith('|') || !SEPARATOR_PATTERN.test(lines[index + 1]?.trim() ?? '')) return [];
    const bodyStart = index + 2;
    const bodyLength = lines.slice(bodyStart).findIndex(bodyLine => !bodyLine.startsWith('|'));
    const body = lines.slice(bodyStart, bodyLength === -1 ? undefined : bodyStart + bodyLength);
    const heading =
      lines
        .slice(0, index)
        .reverse()
        .map(candidate => HEADING_PATTERN.exec(candidate)?.[1])
        .find(found => found !== undefined) ?? '';
    return [{ heading, header: cellsOf(line), rows: body.map(cellsOf) }];
  });
};

/** The tables whose header row is exactly the given column names. */
export const tablesWithHeader = (tables: ReadonlyArray<MarkdownTable>, header: ReadonlyArray<string>): ReadonlyArray<MarkdownTable> =>
  tables.filter(table => table.header.length === header.length && table.header.every((name, index) => name === header[index]));
