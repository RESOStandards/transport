/**
 * The normalized syntax tree that both languages are read into and written from.
 *
 * A Validation Expression and its CEL form produce the same tree, which is what makes the two
 * directions of the transpiler inverses of each other. The tree keeps meaning and drops spelling:
 * grouping parentheses, `[Field]` brackets, the quote style of a string, a leading `+` on a number and
 * comments are not recorded.
 */

export const BINARY_OPERATORS = [
  'or',
  'and',
  'eq',
  'ne',
  'lt',
  'lte',
  'gt',
  'gte',
  'contains',
  'in',
  'add',
  'subtract',
  'concat',
  'multiply',
  'divide',
  'mod'
] as const;

export type BinaryOperator = (typeof BINARY_OPERATORS)[number];

/** The special values of RCP-19 other than `.TRUE.` and `.FALSE.`, spelled as the grammar's reserved words. */
export const SPECIAL_VALUE_NAMES = [
  'EMPTY',
  'TODAY',
  'NOW',
  'ENTRY',
  'OLDVALUE',
  'UPDATEACTION',
  'any',
  'MEMBER_LOGIN_ID',
  'MEMBER_MLS_SECURITY_CLASS',
  'MEMBER_TYPE',
  'MEMBER_MLS_ID',
  'OFFICE_BROKER_MLS_ID',
  'OFFICE_MLS_ID'
] as const;

export type SpecialValueName = (typeof SPECIAL_VALUE_NAMES)[number];

export const COLLECTION_OPERATORS = ['UNION', 'INTERSECTION', 'DIFFERENCE'] as const;

export type CollectionOperator = (typeof COLLECTION_OPERATORS)[number];

/** A field of the record. `last` is true for `LAST Field`, the value before the change. */
export interface FieldNode {
  readonly kind: 'field';
  readonly name: string;
  readonly last: boolean;
}

export interface SpecialValueNode {
  readonly kind: 'special';
  readonly name: SpecialValueName;
}

export interface BooleanNode {
  readonly kind: 'boolean';
  readonly value: boolean;
}

/** `value` is the text of the string, with escapes resolved. */
export interface StringNode {
  readonly kind: 'string';
  readonly value: string;
}

/** `value` is the digits as written, with a leading `-` when negative. It is text so that no precision is lost. */
export interface IntegerNode {
  readonly kind: 'integer';
  readonly value: string;
}

/** `value` is the digits as written, as `digits.digits`, with a leading `-` when negative. */
export interface DecimalNode {
  readonly kind: 'decimal';
  readonly value: string;
}

/** `value` is `YYYY-MM-DD`. */
export interface DateNode {
  readonly kind: 'date';
  readonly value: string;
}

/** `value` is an RFC 3339 timestamp: the offset hour has two digits, and there is no dot without digits after it. */
export interface TimestampNode {
  readonly kind: 'timestamp';
  readonly value: string;
}

/** `(a, b)`, `()` and `LIST(...)`. Duplicates are kept. */
export interface ListNode {
  readonly kind: 'list';
  readonly items: ReadonlyArray<Expression>;
}

/** `SET(...)`. */
export interface SetNode {
  readonly kind: 'set';
  readonly items: ReadonlyArray<Expression>;
}

/** `UNION(...)`, `INTERSECTION(...)` and `DIFFERENCE(...)`. */
export interface CollectionOperationNode {
  readonly kind: 'collection';
  readonly operator: CollectionOperator;
  readonly arguments: ReadonlyArray<Expression>;
}

/** A function call, including `IIF` and `MATCH`. */
export interface CallNode {
  readonly kind: 'call';
  readonly name: string;
  readonly arguments: ReadonlyArray<Expression>;
}

export interface NotNode {
  readonly kind: 'not';
  readonly operand: Expression;
}

export interface BinaryNode {
  readonly kind: 'binary';
  readonly operator: BinaryOperator;
  readonly left: Expression;
  readonly right: Expression;
}

export type LiteralNode = BooleanNode | StringNode | IntegerNode | DecimalNode | DateNode | TimestampNode;

export type Expression =
  | FieldNode
  | SpecialValueNode
  | LiteralNode
  | ListNode
  | SetNode
  | CollectionOperationNode
  | CallNode
  | NotNode
  | BinaryNode;

const LITERAL_KINDS: ReadonlySet<Expression['kind']> = new Set(['boolean', 'string', 'integer', 'decimal', 'date', 'timestamp']);

/** True for a value written out in the expression itself: a string, a number, a date, a timestamp or a boolean. */
export const isLiteral = (node: Expression): node is LiteralNode => LITERAL_KINDS.has(node.kind);
