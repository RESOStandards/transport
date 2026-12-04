/**
 * The names the two languages reserve, and the one rule that keeps a Validation Expression name from
 * colliding with a name CEL already uses.
 */

import { COLLECTION_OPERATORS, SPECIAL_VALUE_NAMES } from './ast.js';

/** CEL environment variable that holds the record before the change. `LAST Field` selects a field of it. */
export const CEL_LAST = 'LAST';
/** CEL environment function for `SET(...)`. Its one argument is a list. */
export const CEL_SET = 'SET';
/** CEL environment function for a date literal such as `#2023-12-04#`. Named after the grammar's token. */
export const CEL_ISO_DATE = 'ISO_DATE';
/** CEL standard function that converts an RFC 3339 string to a timestamp. */
export const CEL_TIMESTAMP = 'timestamp';
/** CEL receiver-style environment function for `.CONTAINS.`. */
export const CEL_CONTAINS = 'contains';
/** CEL receiver-style environment function for `|` concatenation. */
export const CEL_CONCAT = 'concat';

export const VE_IIF = 'IIF';
export const VE_MATCH = 'MATCH';

/**
 * The reserved words of the Validation Expression grammar. The lexer declares them before the name
 * tokens, so none of them can be a field name or a function name.
 */
export const VE_RESERVED_WORDS: ReadonlySet<string> = new Set([
  VE_IIF,
  VE_MATCH,
  'LAST',
  'LIST',
  'SET',
  ...COLLECTION_OPERATORS,
  'TRUE',
  'FALSE',
  'NULL',
  ...SPECIAL_VALUE_NAMES
]);

/**
 * Names that CEL reserves or declares, taken from the CEL language definition: its keywords, its
 * reserved words, its macros and the functions and types of its standard environment. `ISO_DATE` is
 * added because this mapping declares it.
 */
export const CEL_DECLARED_NAMES: ReadonlySet<string> = new Set([
  // Keywords
  'false',
  'in',
  'null',
  'true',
  // Reserved words
  'as',
  'break',
  'const',
  'continue',
  'else',
  'for',
  'function',
  'if',
  'import',
  'let',
  'loop',
  'package',
  'namespace',
  'return',
  'var',
  'void',
  'while',
  // Macros
  'has',
  'all',
  'exists',
  'exists_one',
  'filter',
  'map',
  // Standard functions
  'size',
  'contains',
  'endsWith',
  'matches',
  'startsWith',
  'getDate',
  'getDayOfMonth',
  'getDayOfWeek',
  'getDayOfYear',
  'getFullYear',
  'getHours',
  'getMilliseconds',
  'getMinutes',
  'getMonth',
  'getSeconds',
  // Standard types and conversions
  'bool',
  'bytes',
  'double',
  'duration',
  'dyn',
  'int',
  'list',
  'null_type',
  'string',
  'timestamp',
  'type',
  'uint',
  // Declared by this mapping
  CEL_ISO_DATE
]);

/** The prefix that marks a Validation Expression name that CEL already uses. */
export const CEL_ESCAPE_PREFIX = '_';

/** A function name, and a field name without underscores: a letter, then letters and digits. */
export const VE_ALPHANUM_PATTERN = /^[A-Za-z][A-Za-z0-9]*$/;

/** A field name: a letter, then letters, digits and underscores. */
export const VE_FIELD_NAME_PATTERN = /^[A-Za-z][A-Za-z0-9_]*$/;

/**
 * Writes a Validation Expression field or function name as a CEL identifier. A name that CEL already
 * uses gets a leading underscore. No Validation Expression name starts with an underscore, so the
 * escaped name cannot collide with another one.
 */
export const toCelName = (veName: string): string => (CEL_DECLARED_NAMES.has(veName) ? `${CEL_ESCAPE_PREFIX}${veName}` : veName);

/** Reads an escaped CEL identifier back. Returns undefined when the identifier is not an escaped name. */
export const fromEscapedCelName = (celName: string): string | undefined => {
  const unescaped = celName.startsWith(CEL_ESCAPE_PREFIX) ? celName.slice(CEL_ESCAPE_PREFIX.length) : undefined;
  return unescaped !== undefined && CEL_DECLARED_NAMES.has(unescaped) ? unescaped : undefined;
};
