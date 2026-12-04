/*
 RESO RCP-19 Validation Expression Grammar, Corrected Copy

 By downloading this resource, you agree to the RESO EULA: https://www.reso.org/eula/ Contact
 dev@reso.org if you have questions

 This file is a corrected copy of the ratified RCP-19 grammar, which is kept unchanged next to it as
 ValidationExpression.ratified.g4 and carries this notice:

 Taken from: https://github.com/darnjo/rcp019/blob/master/LICENSE Copyright (c) 2018 Joshua Darnell
 (josh@kurotek.com)

 The ratified grammar is the standard. This copy exists so that a parser can be generated for the
 expressions the RCP-19 specification and its test file contain. Every difference between the two
 files is listed in DEVIATIONS.md, with an input that shows it and the text it follows. The rule
 names and the rule order of the ratified grammar are kept so that the two files can be compared
 side by side.
 */

grammar ValidationExpression;

// Entry rule. The ratified grammar starts at exp and has no rule that requires the end of input.
expression
  : exp EOF
  ;

exp
  : orExp
  ;

orExp
  : andExp (OR andExp)*
  ;

andExp
  : notExp (AND notExp)*
  ;

notExp
  : NOT notExp
  | eqExp
  ;

eqExp
  : cmpExp
  | cmpExp (NE | EQ) cmpExp
  ;

cmpExp
  : cntExp
  | cntExp (LTE | GTE | LT | GT) cntExp
  ;

cntExp
  : sumExp
  | sumExp (CONTAINS | IN) sumExp
  ;

sumExp
  : prodExp ((PLUS | MINUS | CONCAT) prodExp)*
  ;

prodExp
  : atomExp ((ASTERISK | SLASH | MOD) atomExp)*
  ;

// One parenthesized expression is grouping. A list in parentheses has no items or at least two.
// LIST() and SET() are the unambiguous forms and write a list of any size, including one.
// funcExp and collectionExp are operands here, where the ratified grammar has them only at the top.
atomExp
  : LPAREN exp RPAREN
  | list
  | funcExp
  | collectionExp
  | value
  ;

list
  : LPAREN RPAREN
  | LPAREN exp COMMA exp (COMMA exp)* RPAREN
  ;

funcExp
  : func LPAREN (param (COMMA param)*)? RPAREN
  ;

// The arguments of UNION, INTERSECTION and DIFFERENCE are expressions, so that a function that
// returns a collection can be an argument. The ratified grammar takes collectionExp only.
collectionExp
  : (LIST | SET) LPAREN (exp (COMMA exp)*)? RPAREN
  | (UNION | INTERSECTION | DIFFERENCE) LPAREN (exp COMMA exp (COMMA exp)*)? RPAREN
  ;

func
  : IIF
  | MATCH
  | ALPHANUM
  ;

param
  : exp
  ;

value
  : fieldName
  | specValue
  | charValue
  | intValue
  | floatValue
  | timeValue
  ;

fieldName
  : (LAST)? fieldIdentifier
  | LBRACKET (LAST)? fieldIdentifier RBRACKET
  ;

// A name without an underscore lexes as ALPHANUM, and one with an underscore as FIELD_NAME.
fieldIdentifier
  : ALPHANUM
  | FIELD_NAME
  ;

specValue : DOT specOp DOT;

specOp
  : EMPTY
  | TRUE
  | FALSE
  | TODAY
  | NOW
  | ENTRY
  | OLDVALUE
  | MEMBER_LOGIN_ID
  | MEMBER_MLS_SECURITY_CLASS
  | MEMBER_TYPE
  | MEMBER_MLS_ID
  | OFFICE_BROKER_MLS_ID
  | OFFICE_MLS_ID
  | UPDATEACTION
  | ANY
  ;

charValue : QUOTED_TERM;
timeValue : ISO_TIMESTAMP | ISO_DATE;
intValue : (PLUS | MINUS)? INTEGER;
floatValue : (PLUS | MINUS)? DECIMAL;

// Tokens
// Concatenation is one pipe in the ratified grammar and two pipes in its test file. Both are read.
CONCAT: '|' '|'?;
LPAREN: '(';
RPAREN: ')';
SQUOTE: '\'';
QUOTE: '"';
DOT: '.';
ASTERISK: '*';
SLASH: '/';
EXCLAMATION: '!';
DOLLAR: '$';
CARET: '^';
BACKSLASH: '\\';
COLON: ':';
LBRACKET: '[';
RBRACKET: ']';
HASH: '#';

OR: '.OR.';
AND: '.AND.';
NOT: '.NOT.';

EQ: '=';
NE: '!=';
LT: '<';
LTE: '<=';
GT: '>';
GTE: '>=';

CONTAINS: '.CONTAINS.';
IN: '.IN.';
COMMA: ',';
PLUS: '+';
MINUS: '-';
MOD: '.MOD.';

// Reserved words. They are declared before the name tokens, so none of them is a field or function name.
IIF: 'IIF';
MATCH: 'MATCH';
LAST: 'LAST';
LIST: 'LIST';
SET: 'SET';
DIFFERENCE: 'DIFFERENCE';
INTERSECTION: 'INTERSECTION';
UNION: 'UNION';
TRUE: 'TRUE';
FALSE: 'FALSE';
EMPTY: 'EMPTY';
NULL: 'NULL';
TODAY: 'TODAY';
NOW: 'NOW';
ENTRY: 'ENTRY';
OLDVALUE: 'OLDVALUE';
UPDATEACTION: 'UPDATEACTION';
ANY: 'any';

// See: Data Dictionary Member and Office Resources
MEMBER_LOGIN_ID: 'MEMBER_LOGIN_ID';
MEMBER_MLS_SECURITY_CLASS: 'MEMBER_MLS_SECURITY_CLASS';
MEMBER_TYPE: 'MEMBER_TYPE';
MEMBER_MLS_ID: 'MEMBER_MLS_ID';
OFFICE_BROKER_MLS_ID: 'OFFICE_BROKER_MLS_ID';
OFFICE_MLS_ID: 'OFFICE_MLS_ID';

// Function names and field names without an underscore.
ALPHANUM: ALPHA (ALPHA | DIGIT)*;

// Field names with an underscore. The ratified grammar lists five names and marks the list TODO.
FIELD_NAME: ALPHA (ALPHA | DIGIT | '_')*;

INTEGER: DIGIT+;
DECIMAL: DIGIT+ '.' DIGIT+;

// A backslash is written as two, and a double quote inside a double-quoted term as backslash quote.
QUOTED_TERM
  : QUOTE (~[\\"] | '\\\\' | '\\"')* QUOTE
  | SQUOTE (~[\\'] | '\\\\')* SQUOTE
  ;

// #2023-12-04T06:12:24.00Z# #2023-12-04T06:12:24.00-7:00# #2023-12-04T06:12:24.00+7:00#
ISO_TIMESTAMP
  : HASH YEAR '-' MONTH '-' DAY 'T' HOUR COLON MINUTE COLON SECOND DOT DIGIT*
    ('Z' | (PLUS | MINUS) OFFSET_HOUR COLON MINUTE) HASH
  ;

// #2023-12-04#
ISO_DATE: HASH YEAR '-' MONTH '-' DAY HASH;

fragment ALPHA: ('a' ..'z' | 'A' ..'Z');
fragment DIGIT: ('0' ..'9');
fragment YEAR: DIGIT DIGIT DIGIT DIGIT;
fragment MONTH: '0' DIGIT | '1' [0-2];
fragment DAY: [0-3] DIGIT;
fragment HOUR: [0-1] DIGIT | '2' [0-3];
fragment MINUTE: [0-5] DIGIT;
fragment SECOND: [0-5] DIGIT;
fragment OFFSET_HOUR: '0'? DIGIT | '1' [0-2];

//added support for c++ style comments
SLASH_STAR_COMMENT: '/*' .+? '*/' -> skip;
SLASH_SLASH_COMMENT: '//' .+? ('\n' | EOF) -> skip;

WS: [ \t\n\r]+ -> skip;
