/**
 * Reading and writing the literals of both languages: strings, dates and timestamps.
 */

const BACKSLASH = '\\';
const SINGLE_QUOTE = "'";
const DOUBLE_QUOTE = '"';

// ---------------------------------------------------------------------------
// Validation Expression strings
// ---------------------------------------------------------------------------

/**
 * Reads a quoted term. The corrected grammar admits two escapes: two backslashes for a backslash, and
 * a backslash and a double quote for a double quote inside a double-quoted term.
 */
export const decodeVeString = (token: string): string => token.slice(1, -1).replace(/\\([\\"])/g, '$1');

/**
 * Writes a string as a quoted term. Single quotes are used unless the text contains one, because a
 * single-quoted term has no way to hold a single quote.
 */
export const encodeVeString = (value: string): string => {
  const escapedBackslashes = value.replaceAll(BACKSLASH, BACKSLASH + BACKSLASH);
  return value.includes(SINGLE_QUOTE)
    ? `${DOUBLE_QUOTE}${escapedBackslashes.replaceAll(DOUBLE_QUOTE, BACKSLASH + DOUBLE_QUOTE)}${DOUBLE_QUOTE}`
    : `${SINGLE_QUOTE}${escapedBackslashes}${SINGLE_QUOTE}`;
};

// ---------------------------------------------------------------------------
// CEL strings
// ---------------------------------------------------------------------------

const CEL_SIMPLE_ESCAPES: Readonly<Record<string, string>> = {
  a: '\u0007',
  b: '\b',
  f: '\f',
  n: '\n',
  r: '\r',
  t: '\t',
  v: '\v',
  [BACKSLASH]: BACKSLASH,
  '?': '?',
  [DOUBLE_QUOTE]: DOUBLE_QUOTE,
  [SINGLE_QUOTE]: SINGLE_QUOTE,
  '`': '`'
};

// The escape sequences of the CEL language definition, in the order the lexer tries them.
const CEL_ESCAPE_PATTERN = /\\(?:([abfnrtv\\?"'`])|[xX]([0-9a-fA-F]{2})|u([0-9a-fA-F]{4})|U([0-9a-fA-F]{8})|([0-3][0-7]{2}))/g;

const CEL_RAW_PREFIX_PATTERN = /^[rR]/;
const TRIPLE_QUOTE_LENGTH = 3;

// U+10FFFF is the last Unicode code point, and U+D800 to U+DFFF are surrogates, which are not characters.
const isUnicodeScalar = (codePoint: number): boolean => codePoint <= 0x10ffff && (codePoint < 0xd800 || codePoint > 0xdfff);

// The groups of CEL_ESCAPE_PATTERN after the simple escape: hexadecimal, four-digit, eight-digit and octal.
const escapeCodePoint = (
  hex: string | undefined,
  unicode4: string | undefined,
  unicode8: string | undefined,
  octal: string | undefined
): number => (octal !== undefined ? Number.parseInt(octal, 8) : Number.parseInt(hex ?? unicode4 ?? unicode8 ?? '', 16));

/**
 * Reads a CEL string literal: single-quoted, double-quoted or triple-quoted, with or without the raw
 * prefix. Returns undefined when an escape names a code point that is not a Unicode character.
 */
export const decodeCelString = (token: string): string | undefined => {
  const raw = CEL_RAW_PREFIX_PATTERN.test(token);
  const quoted = raw ? token.slice(1) : token;
  const quote = quoted.charAt(0);
  const delimiterLength = quoted.startsWith(quote.repeat(TRIPLE_QUOTE_LENGTH)) ? TRIPLE_QUOTE_LENGTH : 1;
  const body = quoted.slice(delimiterLength, -delimiterLength);
  if (raw) return body;
  const everyEscapeIsACharacter = [...body.matchAll(CEL_ESCAPE_PATTERN)].every(
    ([, simple, hex, unicode4, unicode8, octal]) => simple !== undefined || isUnicodeScalar(escapeCodePoint(hex, unicode4, unicode8, octal))
  );
  return everyEscapeIsACharacter
    ? body.replace(
        CEL_ESCAPE_PATTERN,
        (
          whole: string,
          simple: string | undefined,
          hex: string | undefined,
          unicode4: string | undefined,
          unicode8: string | undefined,
          octal: string | undefined
        ): string =>
          simple !== undefined
            ? (CEL_SIMPLE_ESCAPES[simple] ?? whole)
            : String.fromCodePoint(escapeCodePoint(hex, unicode4, unicode8, octal))
      )
    : undefined;
};

/**
 * Writes a string as a CEL literal. Single quotes are used unless the text contains a single quote and
 * no double quote. A CEL string cannot hold a raw line break, so those are written as escapes.
 */
export const encodeCelString = (value: string): string => {
  const quote = value.includes(SINGLE_QUOTE) && !value.includes(DOUBLE_QUOTE) ? DOUBLE_QUOTE : SINGLE_QUOTE;
  const body = value
    .replaceAll(BACKSLASH, BACKSLASH + BACKSLASH)
    .replaceAll(quote, BACKSLASH + quote)
    .replaceAll('\n', `${BACKSLASH}n`)
    .replaceAll('\r', `${BACKSLASH}r`);
  return `${quote}${body}${quote}`;
};

// ---------------------------------------------------------------------------
// Dates and timestamps
// ---------------------------------------------------------------------------

const DATE_PART = '\\d{4}-(?:0\\d|1[0-2])-[0-3]\\d';
const TIME_PART = '(?:[01]\\d|2[0-3]):[0-5]\\d:[0-5]\\d';

/** `YYYY-MM-DD`, with the same ranges as the corrected grammar's `ISO_DATE` token. */
export const DATE_PATTERN = new RegExp(`^${DATE_PART}$`);

/** An RFC 3339 timestamp with the same ranges as the corrected grammar's `ISO_TIMESTAMP` token. */
export const TIMESTAMP_PATTERN = new RegExp(`^${DATE_PART}T${TIME_PART}(?:\\.\\d+)?(?:Z|[+-](?:0\\d|1[0-2]):[0-5]\\d)$`);

const VE_TIMESTAMP_PARTS = new RegExp(`^(${DATE_PART}T${TIME_PART})\\.(\\d*)(Z|[+-])(\\d{1,2})?(:[0-5]\\d)?$`);
const RFC_TIMESTAMP_PARTS = new RegExp(`^(${DATE_PART}T${TIME_PART})(?:\\.(\\d+))?(Z|[+-].*)$`);

const HASH_LENGTH = 1;

/** Reads a date token such as `#2023-12-04#`. */
export const decodeVeDate = (token: string): string => token.slice(HASH_LENGTH, -HASH_LENGTH);

export const encodeVeDate = (value: string): string => `#${value}#`;

/**
 * Reads a timestamp token into RFC 3339 form. The grammar always writes the dot after the seconds and
 * lets the offset hour have one digit. RFC 3339 has no dot without digits and needs two digits.
 */
export const decodeVeTimestamp = (token: string): string => {
  const [, dateTime = '', fraction = '', zone = '', offsetHour, offsetMinute] = VE_TIMESTAMP_PARTS.exec(decodeVeDate(token)) ?? [];
  const fractionText = fraction.length > 0 ? `.${fraction}` : '';
  const zoneText = offsetHour !== undefined ? `${zone}${offsetHour.padStart(2, '0')}${offsetMinute ?? ''}` : zone;
  return `${dateTime}${fractionText}${zoneText}`;
};

/** Writes an RFC 3339 timestamp as a token. The dot after the seconds is required by the grammar. */
export const encodeVeTimestamp = (value: string): string => {
  const [, dateTime = '', fraction = '', zone = ''] = RFC_TIMESTAMP_PARTS.exec(value) ?? [];
  return `#${dateTime}.${fraction}${zone}#`;
};
