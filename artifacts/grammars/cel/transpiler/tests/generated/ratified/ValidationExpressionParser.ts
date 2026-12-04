// Generated from grammar/ValidationExpression.ratified.g4 by antlr-ng 1.0.10. Do not edit.
// To regenerate, run: npm run generate
// @ts-nocheck

import * as antlr from "antlr4ng";
import { Token } from "antlr4ng";

// for running tests with parameters, TODO: discuss strategy for typed parameters in CI
// eslint-disable-next-line no-unused-vars
type int = number;


export class ValidationExpressionParser extends antlr.Parser {
    public static readonly CONCAT = 1;
    public static readonly LPAREN = 2;
    public static readonly RPAREN = 3;
    public static readonly SQUOTE = 4;
    public static readonly QUOTE = 5;
    public static readonly DOT = 6;
    public static readonly ASTERISK = 7;
    public static readonly SLASH = 8;
    public static readonly EXCLAMATION = 9;
    public static readonly DOLLAR = 10;
    public static readonly CARET = 11;
    public static readonly BACKSLASH = 12;
    public static readonly SINGLE_SPACE = 13;
    public static readonly COLON = 14;
    public static readonly PIPE = 15;
    public static readonly LBRACKET = 16;
    public static readonly RBRACKET = 17;
    public static readonly HASH = 18;
    public static readonly OR = 19;
    public static readonly AND = 20;
    public static readonly NOT = 21;
    public static readonly EQ = 22;
    public static readonly NE = 23;
    public static readonly LT = 24;
    public static readonly LTE = 25;
    public static readonly GT = 26;
    public static readonly GTE = 27;
    public static readonly CONTAINS = 28;
    public static readonly IN = 29;
    public static readonly COMMA = 30;
    public static readonly PLUS = 31;
    public static readonly MINUS = 32;
    public static readonly MOD = 33;
    public static readonly IIF = 34;
    public static readonly MATCH = 35;
    public static readonly LAST = 36;
    public static readonly LIST = 37;
    public static readonly SET = 38;
    public static readonly DIFFERENCE = 39;
    public static readonly INTERSECTION = 40;
    public static readonly UNION = 41;
    public static readonly TRUE = 42;
    public static readonly FALSE = 43;
    public static readonly EMPTY = 44;
    public static readonly NULL = 45;
    public static readonly TODAY = 46;
    public static readonly NOW = 47;
    public static readonly ENTRY = 48;
    public static readonly OLDVALUE = 49;
    public static readonly UPDATEACTION = 50;
    public static readonly ANY = 51;
    public static readonly MEMBER_LOGIN_ID = 52;
    public static readonly MEMBER_MLS_SECURITY_CLASS = 53;
    public static readonly MEMBER_TYPE = 54;
    public static readonly MEMBER_MLS_ID = 55;
    public static readonly OFFICE_BROKER_MLS_ID = 56;
    public static readonly OFFICE_MLS_ID = 57;
    public static readonly ALPHA = 58;
    public static readonly DIGIT = 59;
    public static readonly RESO_SPECIAL_TOKENS = 60;
    public static readonly FIELD_NAME = 61;
    public static readonly SPECFUNC = 62;
    public static readonly SPECOP = 63;
    public static readonly ALPHANUM = 64;
    public static readonly QUOTED_TERM = 65;
    public static readonly ISO_TIMESTAMP = 66;
    public static readonly ISO_DATE = 67;
    public static readonly YEAR = 68;
    public static readonly MONTH = 69;
    public static readonly DAY = 70;
    public static readonly SLASH_STAR_COMMENT = 71;
    public static readonly SLASH_SLASH_COMMENT = 72;
    public static readonly WS = 73;
    public static readonly RULE_exp = 0;
    public static readonly RULE_orExp = 1;
    public static readonly RULE_andExp = 2;
    public static readonly RULE_notExp = 3;
    public static readonly RULE_eqExp = 4;
    public static readonly RULE_cmpExp = 5;
    public static readonly RULE_cntExp = 6;
    public static readonly RULE_sumExp = 7;
    public static readonly RULE_prodExp = 8;
    public static readonly RULE_atomExp = 9;
    public static readonly RULE_list = 10;
    public static readonly RULE_funcExp = 11;
    public static readonly RULE_collectionExp = 12;
    public static readonly RULE_func = 13;
    public static readonly RULE_param = 14;
    public static readonly RULE_value = 15;
    public static readonly RULE_fieldName = 16;
    public static readonly RULE_specValue = 17;
    public static readonly RULE_charValue = 18;
    public static readonly RULE_timeValue = 19;
    public static readonly RULE_intValue = 20;
    public static readonly RULE_floatValue = 21;

    public static readonly literalNames = [
        null, null, "'('", "')'", "'''", "'\"'", "'.'", "'*'", "'/'", "'!'", 
        "'$'", "'^'", "'\\'", "' '", "':'", "'|'", "'['", "']'", "'#'", 
        "'.OR.'", "'.AND.'", "'.NOT.'", "'='", null, "'<'", null, "'>'", 
        null, "'.CONTAINS.'", "'.IN.'", "','", "'+'", "'-'", "'.MOD.'", 
        "'IIF'", "'MATCH'", "'LAST'", "'LIST'", "'SET'", "'DIFFERENCE'", 
        "'INTERSECTION'", "'UNION'", "'TRUE'", "'FALSE'", "'EMPTY'", "'NULL'", 
        "'TODAY'", "'NOW'", "'ENTRY'", "'OLDVALUE'", "'UPDATEACTION'", "'any'", 
        "'MEMBER_LOGIN_ID'", "'MEMBER_MLS_SECURITY_CLASS'", "'MEMBER_TYPE'", 
        "'MEMBER_MLS_ID'", "'OFFICE_BROKER_MLS_ID'", "'OFFICE_MLS_ID'"
    ];

    public static readonly symbolicNames = [
        null, "CONCAT", "LPAREN", "RPAREN", "SQUOTE", "QUOTE", "DOT", "ASTERISK", 
        "SLASH", "EXCLAMATION", "DOLLAR", "CARET", "BACKSLASH", "SINGLE_SPACE", 
        "COLON", "PIPE", "LBRACKET", "RBRACKET", "HASH", "OR", "AND", "NOT", 
        "EQ", "NE", "LT", "LTE", "GT", "GTE", "CONTAINS", "IN", "COMMA", 
        "PLUS", "MINUS", "MOD", "IIF", "MATCH", "LAST", "LIST", "SET", "DIFFERENCE", 
        "INTERSECTION", "UNION", "TRUE", "FALSE", "EMPTY", "NULL", "TODAY", 
        "NOW", "ENTRY", "OLDVALUE", "UPDATEACTION", "ANY", "MEMBER_LOGIN_ID", 
        "MEMBER_MLS_SECURITY_CLASS", "MEMBER_TYPE", "MEMBER_MLS_ID", "OFFICE_BROKER_MLS_ID", 
        "OFFICE_MLS_ID", "ALPHA", "DIGIT", "RESO_SPECIAL_TOKENS", "FIELD_NAME", 
        "SPECFUNC", "SPECOP", "ALPHANUM", "QUOTED_TERM", "ISO_TIMESTAMP", 
        "ISO_DATE", "YEAR", "MONTH", "DAY", "SLASH_STAR_COMMENT", "SLASH_SLASH_COMMENT", 
        "WS"
    ];
    public static readonly ruleNames = [
        "exp", "orExp", "andExp", "notExp", "eqExp", "cmpExp", "cntExp", 
        "sumExp", "prodExp", "atomExp", "list", "funcExp", "collectionExp", 
        "func", "param", "value", "fieldName", "specValue", "charValue", 
        "timeValue", "intValue", "floatValue",
    ];

    public get grammarFileName(): string { return "ValidationExpression.g4"; }
    public get literalNames(): (string | null)[] { return ValidationExpressionParser.literalNames; }
    public get symbolicNames(): (string | null)[] { return ValidationExpressionParser.symbolicNames; }
    public get ruleNames(): string[] { return ValidationExpressionParser.ruleNames; }
    public get serializedATN(): number[] { return ValidationExpressionParser._serializedATN; }

    protected createFailedPredicateException(predicate?: string, message?: string): antlr.FailedPredicateException {
        return new antlr.FailedPredicateException(this, predicate, message);
    }

    public constructor(input: antlr.TokenStream) {
        super(input);
        this.interpreter = new antlr.ParserATNSimulator(this, ValidationExpressionParser._ATN, ValidationExpressionParser.decisionsToDFA, new antlr.PredictionContextCache());
    }
    public exp(): ExpContext {
        let localContext = new ExpContext(this.context, this.state);
        this.enterRule(localContext, 0, ValidationExpressionParser.RULE_exp);
        try {
            this.state = 47;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.LPAREN:
            case ValidationExpressionParser.DOT:
            case ValidationExpressionParser.LBRACKET:
            case ValidationExpressionParser.HASH:
            case ValidationExpressionParser.NOT:
            case ValidationExpressionParser.PLUS:
            case ValidationExpressionParser.MINUS:
            case ValidationExpressionParser.LAST:
            case ValidationExpressionParser.DIGIT:
            case ValidationExpressionParser.FIELD_NAME:
            case ValidationExpressionParser.QUOTED_TERM:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 44;
                this.orExp();
                }
                break;
            case ValidationExpressionParser.LIST:
            case ValidationExpressionParser.SET:
            case ValidationExpressionParser.DIFFERENCE:
            case ValidationExpressionParser.INTERSECTION:
            case ValidationExpressionParser.UNION:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 45;
                this.collectionExp();
                }
                break;
            case ValidationExpressionParser.SPECFUNC:
            case ValidationExpressionParser.ALPHANUM:
                this.enterOuterAlt(localContext, 3);
                {
                this.state = 46;
                this.funcExp();
                }
                break;
            default:
                throw new antlr.NoViableAltException(this);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public orExp(): OrExpContext {
        let localContext = new OrExpContext(this.context, this.state);
        this.enterRule(localContext, 2, ValidationExpressionParser.RULE_orExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 49;
            this.andExp();
            this.state = 54;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while (_la === 19) {
                {
                {
                this.state = 50;
                this.match(ValidationExpressionParser.OR);
                this.state = 51;
                this.andExp();
                }
                }
                this.state = 56;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
            }
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public andExp(): AndExpContext {
        let localContext = new AndExpContext(this.context, this.state);
        this.enterRule(localContext, 4, ValidationExpressionParser.RULE_andExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 57;
            this.notExp();
            this.state = 62;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while (_la === 20) {
                {
                {
                this.state = 58;
                this.match(ValidationExpressionParser.AND);
                this.state = 59;
                this.notExp();
                }
                }
                this.state = 64;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
            }
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public notExp(): NotExpContext {
        let localContext = new NotExpContext(this.context, this.state);
        this.enterRule(localContext, 6, ValidationExpressionParser.RULE_notExp);
        try {
            this.state = 68;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.NOT:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 65;
                this.match(ValidationExpressionParser.NOT);
                this.state = 66;
                this.notExp();
                }
                break;
            case ValidationExpressionParser.LPAREN:
            case ValidationExpressionParser.DOT:
            case ValidationExpressionParser.LBRACKET:
            case ValidationExpressionParser.HASH:
            case ValidationExpressionParser.PLUS:
            case ValidationExpressionParser.MINUS:
            case ValidationExpressionParser.LAST:
            case ValidationExpressionParser.DIGIT:
            case ValidationExpressionParser.FIELD_NAME:
            case ValidationExpressionParser.QUOTED_TERM:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 67;
                this.eqExp();
                }
                break;
            default:
                throw new antlr.NoViableAltException(this);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public eqExp(): EqExpContext {
        let localContext = new EqExpContext(this.context, this.state);
        this.enterRule(localContext, 8, ValidationExpressionParser.RULE_eqExp);
        let _la: number;
        try {
            this.state = 75;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 4, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 70;
                this.cmpExp();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 71;
                this.cmpExp();
                this.state = 72;
                _la = this.tokenStream.LA(1);
                if(!(_la === 22 || _la === 23)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 73;
                this.cmpExp();
                }
                break;
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public cmpExp(): CmpExpContext {
        let localContext = new CmpExpContext(this.context, this.state);
        this.enterRule(localContext, 10, ValidationExpressionParser.RULE_cmpExp);
        let _la: number;
        try {
            this.state = 82;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 5, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 77;
                this.cntExp();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 78;
                this.cntExp();
                this.state = 79;
                _la = this.tokenStream.LA(1);
                if(!((((_la) & ~0x1F) === 0 && ((1 << _la) & 251658240) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 80;
                this.cntExp();
                }
                break;
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public cntExp(): CntExpContext {
        let localContext = new CntExpContext(this.context, this.state);
        this.enterRule(localContext, 12, ValidationExpressionParser.RULE_cntExp);
        let _la: number;
        try {
            this.state = 89;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 6, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 84;
                this.sumExp();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 85;
                this.sumExp();
                this.state = 86;
                _la = this.tokenStream.LA(1);
                if(!(_la === 28 || _la === 29)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 87;
                this.sumExp();
                }
                break;
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public sumExp(): SumExpContext {
        let localContext = new SumExpContext(this.context, this.state);
        this.enterRule(localContext, 14, ValidationExpressionParser.RULE_sumExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 91;
            this.prodExp();
            this.state = 96;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while (((((_la - 1)) & ~0x1F) === 0 && ((1 << (_la - 1)) & 3221225473) !== 0)) {
                {
                {
                this.state = 92;
                _la = this.tokenStream.LA(1);
                if(!(((((_la - 1)) & ~0x1F) === 0 && ((1 << (_la - 1)) & 3221225473) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 93;
                this.prodExp();
                }
                }
                this.state = 98;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
            }
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public prodExp(): ProdExpContext {
        let localContext = new ProdExpContext(this.context, this.state);
        this.enterRule(localContext, 16, ValidationExpressionParser.RULE_prodExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 99;
            this.atomExp();
            this.state = 104;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while (((((_la - 7)) & ~0x1F) === 0 && ((1 << (_la - 7)) & 67108867) !== 0)) {
                {
                {
                this.state = 100;
                _la = this.tokenStream.LA(1);
                if(!(((((_la - 7)) & ~0x1F) === 0 && ((1 << (_la - 7)) & 67108867) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 101;
                this.atomExp();
                }
                }
                this.state = 106;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
            }
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public atomExp(): AtomExpContext {
        let localContext = new AtomExpContext(this.context, this.state);
        this.enterRule(localContext, 18, ValidationExpressionParser.RULE_atomExp);
        try {
            this.state = 113;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 9, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 107;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 108;
                this.exp();
                this.state = 109;
                this.match(ValidationExpressionParser.RPAREN);
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 111;
                this.list();
                }
                break;
            case 3:
                this.enterOuterAlt(localContext, 3);
                {
                this.state = 112;
                this.value();
                }
                break;
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public list(): ListContext {
        let localContext = new ListContext(this.context, this.state);
        this.enterRule(localContext, 20, ValidationExpressionParser.RULE_list);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 115;
            this.match(ValidationExpressionParser.LPAREN);
            this.state = 124;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            if (((((_la - 2)) & ~0x1F) === 0 && ((1 << (_la - 2)) & 1611218961) !== 0) || ((((_la - 36)) & ~0x1F) === 0 && ((1 << (_la - 36)) & 914358335) !== 0)) {
                {
                this.state = 116;
                this.exp();
                this.state = 121;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                while (_la === 30) {
                    {
                    {
                    this.state = 117;
                    this.match(ValidationExpressionParser.COMMA);
                    this.state = 118;
                    this.exp();
                    }
                    }
                    this.state = 123;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                }
                }
            }

            this.state = 126;
            this.match(ValidationExpressionParser.RPAREN);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public funcExp(): FuncExpContext {
        let localContext = new FuncExpContext(this.context, this.state);
        this.enterRule(localContext, 22, ValidationExpressionParser.RULE_funcExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 128;
            this.func();
            this.state = 129;
            this.match(ValidationExpressionParser.LPAREN);
            this.state = 138;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            if (((((_la - 2)) & ~0x1F) === 0 && ((1 << (_la - 2)) & 1611218961) !== 0) || ((((_la - 36)) & ~0x1F) === 0 && ((1 << (_la - 36)) & 914358335) !== 0)) {
                {
                this.state = 130;
                this.param();
                this.state = 135;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                while (_la === 30) {
                    {
                    {
                    this.state = 131;
                    this.match(ValidationExpressionParser.COMMA);
                    this.state = 132;
                    this.param();
                    }
                    }
                    this.state = 137;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                }
                }
            }

            this.state = 140;
            this.match(ValidationExpressionParser.RPAREN);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public collectionExp(): CollectionExpContext {
        let localContext = new CollectionExpContext(this.context, this.state);
        this.enterRule(localContext, 24, ValidationExpressionParser.RULE_collectionExp);
        let _la: number;
        try {
            this.state = 170;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.LIST:
            case ValidationExpressionParser.SET:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 142;
                _la = this.tokenStream.LA(1);
                if(!(_la === 37 || _la === 38)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 143;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 152;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if (((((_la - 2)) & ~0x1F) === 0 && ((1 << (_la - 2)) & 1611218961) !== 0) || ((((_la - 36)) & ~0x1F) === 0 && ((1 << (_la - 36)) & 914358335) !== 0)) {
                    {
                    this.state = 144;
                    this.exp();
                    this.state = 149;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                    while (_la === 30) {
                        {
                        {
                        this.state = 145;
                        this.match(ValidationExpressionParser.COMMA);
                        this.state = 146;
                        this.exp();
                        }
                        }
                        this.state = 151;
                        this.errorHandler.sync(this);
                        _la = this.tokenStream.LA(1);
                    }
                    }
                }

                this.state = 154;
                this.match(ValidationExpressionParser.RPAREN);
                }
                break;
            case ValidationExpressionParser.DIFFERENCE:
            case ValidationExpressionParser.INTERSECTION:
            case ValidationExpressionParser.UNION:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 155;
                _la = this.tokenStream.LA(1);
                if(!(((((_la - 39)) & ~0x1F) === 0 && ((1 << (_la - 39)) & 7) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 156;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 167;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if (((((_la - 37)) & ~0x1F) === 0 && ((1 << (_la - 37)) & 31) !== 0)) {
                    {
                    this.state = 157;
                    this.collectionExp();
                    this.state = 158;
                    this.match(ValidationExpressionParser.COMMA);
                    this.state = 159;
                    this.collectionExp();
                    this.state = 164;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                    while (_la === 30) {
                        {
                        {
                        this.state = 160;
                        this.match(ValidationExpressionParser.COMMA);
                        this.state = 161;
                        this.collectionExp();
                        }
                        }
                        this.state = 166;
                        this.errorHandler.sync(this);
                        _la = this.tokenStream.LA(1);
                    }
                    }
                }

                this.state = 169;
                this.match(ValidationExpressionParser.RPAREN);
                }
                break;
            default:
                throw new antlr.NoViableAltException(this);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public func(): FuncContext {
        let localContext = new FuncContext(this.context, this.state);
        this.enterRule(localContext, 26, ValidationExpressionParser.RULE_func);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 172;
            _la = this.tokenStream.LA(1);
            if(!(_la === 62 || _la === 64)) {
            this.errorHandler.recoverInline(this);
            }
            else {
                this.errorHandler.reportMatch(this);
                this.consume();
            }
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public param(): ParamContext {
        let localContext = new ParamContext(this.context, this.state);
        this.enterRule(localContext, 28, ValidationExpressionParser.RULE_param);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 174;
            this.exp();
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public value(): ValueContext {
        let localContext = new ValueContext(this.context, this.state);
        this.enterRule(localContext, 30, ValidationExpressionParser.RULE_value);
        try {
            this.state = 182;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 19, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 176;
                this.fieldName();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 177;
                this.specValue();
                }
                break;
            case 3:
                this.enterOuterAlt(localContext, 3);
                {
                this.state = 178;
                this.charValue();
                }
                break;
            case 4:
                this.enterOuterAlt(localContext, 4);
                {
                this.state = 179;
                this.intValue();
                }
                break;
            case 5:
                this.enterOuterAlt(localContext, 5);
                {
                this.state = 180;
                this.floatValue();
                }
                break;
            case 6:
                this.enterOuterAlt(localContext, 6);
                {
                this.state = 181;
                this.timeValue();
                }
                break;
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public fieldName(): FieldNameContext {
        let localContext = new FieldNameContext(this.context, this.state);
        this.enterRule(localContext, 32, ValidationExpressionParser.RULE_fieldName);
        let _la: number;
        try {
            this.state = 194;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.LAST:
            case ValidationExpressionParser.FIELD_NAME:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 185;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if (_la === 36) {
                    {
                    this.state = 184;
                    this.match(ValidationExpressionParser.LAST);
                    }
                }

                this.state = 187;
                this.match(ValidationExpressionParser.FIELD_NAME);
                }
                break;
            case ValidationExpressionParser.LBRACKET:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 188;
                this.match(ValidationExpressionParser.LBRACKET);
                this.state = 190;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if (_la === 36) {
                    {
                    this.state = 189;
                    this.match(ValidationExpressionParser.LAST);
                    }
                }

                this.state = 192;
                this.match(ValidationExpressionParser.FIELD_NAME);
                this.state = 193;
                this.match(ValidationExpressionParser.RBRACKET);
                }
                break;
            default:
                throw new antlr.NoViableAltException(this);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public specValue(): SpecValueContext {
        let localContext = new SpecValueContext(this.context, this.state);
        this.enterRule(localContext, 34, ValidationExpressionParser.RULE_specValue);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 196;
            this.match(ValidationExpressionParser.DOT);
            this.state = 197;
            this.match(ValidationExpressionParser.FIELD_NAME);
            this.state = 198;
            this.match(ValidationExpressionParser.DOT);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public charValue(): CharValueContext {
        let localContext = new CharValueContext(this.context, this.state);
        this.enterRule(localContext, 36, ValidationExpressionParser.RULE_charValue);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 200;
            this.match(ValidationExpressionParser.QUOTED_TERM);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public timeValue(): TimeValueContext {
        let localContext = new TimeValueContext(this.context, this.state);
        this.enterRule(localContext, 38, ValidationExpressionParser.RULE_timeValue);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 202;
            this.match(ValidationExpressionParser.HASH);
            this.state = 203;
            this.match(ValidationExpressionParser.ISO_TIMESTAMP);
            this.state = 204;
            this.match(ValidationExpressionParser.HASH);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public intValue(): IntValueContext {
        let localContext = new IntValueContext(this.context, this.state);
        this.enterRule(localContext, 40, ValidationExpressionParser.RULE_intValue);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 207;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            if (_la === 31 || _la === 32) {
                {
                this.state = 206;
                _la = this.tokenStream.LA(1);
                if(!(_la === 31 || _la === 32)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                }
            }

            this.state = 210;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            do {
                {
                {
                this.state = 209;
                this.match(ValidationExpressionParser.DIGIT);
                }
                }
                this.state = 212;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
            } while (_la === 59);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }
    public floatValue(): FloatValueContext {
        let localContext = new FloatValueContext(this.context, this.state);
        this.enterRule(localContext, 42, ValidationExpressionParser.RULE_floatValue);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 214;
            this.intValue();
            this.state = 215;
            this.match(ValidationExpressionParser.DOT);
            this.state = 217;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            do {
                {
                {
                this.state = 216;
                this.match(ValidationExpressionParser.DIGIT);
                }
                }
                this.state = 219;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
            } while (_la === 59);
            }
        }
        catch (re) {
            if (re instanceof antlr.RecognitionException) {
                this.errorHandler.reportError(this, re);
                this.errorHandler.recover(this, re);
            } else {
                throw re;
            }
        }
        finally {
            this.exitRule();
        }
        return localContext;
    }

    public static readonly _serializedATN: number[] = [
        4,1,73,222,2,0,7,0,2,1,7,1,2,2,7,2,2,3,7,3,2,4,7,4,2,5,7,5,2,6,7,
        6,2,7,7,7,2,8,7,8,2,9,7,9,2,10,7,10,2,11,7,11,2,12,7,12,2,13,7,13,
        2,14,7,14,2,15,7,15,2,16,7,16,2,17,7,17,2,18,7,18,2,19,7,19,2,20,
        7,20,2,21,7,21,1,0,1,0,1,0,3,0,48,8,0,1,1,1,1,1,1,5,1,53,8,1,10,
        1,12,1,56,9,1,1,2,1,2,1,2,5,2,61,8,2,10,2,12,2,64,9,2,1,3,1,3,1,
        3,3,3,69,8,3,1,4,1,4,1,4,1,4,1,4,3,4,76,8,4,1,5,1,5,1,5,1,5,1,5,
        3,5,83,8,5,1,6,1,6,1,6,1,6,1,6,3,6,90,8,6,1,7,1,7,1,7,5,7,95,8,7,
        10,7,12,7,98,9,7,1,8,1,8,1,8,5,8,103,8,8,10,8,12,8,106,9,8,1,9,1,
        9,1,9,1,9,1,9,1,9,3,9,114,8,9,1,10,1,10,1,10,1,10,5,10,120,8,10,
        10,10,12,10,123,9,10,3,10,125,8,10,1,10,1,10,1,11,1,11,1,11,1,11,
        1,11,5,11,134,8,11,10,11,12,11,137,9,11,3,11,139,8,11,1,11,1,11,
        1,12,1,12,1,12,1,12,1,12,5,12,148,8,12,10,12,12,12,151,9,12,3,12,
        153,8,12,1,12,1,12,1,12,1,12,1,12,1,12,1,12,1,12,5,12,163,8,12,10,
        12,12,12,166,9,12,3,12,168,8,12,1,12,3,12,171,8,12,1,13,1,13,1,14,
        1,14,1,15,1,15,1,15,1,15,1,15,1,15,3,15,183,8,15,1,16,3,16,186,8,
        16,1,16,1,16,1,16,3,16,191,8,16,1,16,1,16,3,16,195,8,16,1,17,1,17,
        1,17,1,17,1,18,1,18,1,19,1,19,1,19,1,19,1,20,3,20,208,8,20,1,20,
        4,20,211,8,20,11,20,12,20,212,1,21,1,21,1,21,4,21,218,8,21,11,21,
        12,21,219,1,21,0,0,22,0,2,4,6,8,10,12,14,16,18,20,22,24,26,28,30,
        32,34,36,38,40,42,0,9,1,0,22,23,1,0,24,27,1,0,28,29,2,0,1,1,31,32,
        2,0,7,8,33,33,1,0,37,38,1,0,39,41,2,0,62,62,64,64,1,0,31,32,231,
        0,47,1,0,0,0,2,49,1,0,0,0,4,57,1,0,0,0,6,68,1,0,0,0,8,75,1,0,0,0,
        10,82,1,0,0,0,12,89,1,0,0,0,14,91,1,0,0,0,16,99,1,0,0,0,18,113,1,
        0,0,0,20,115,1,0,0,0,22,128,1,0,0,0,24,170,1,0,0,0,26,172,1,0,0,
        0,28,174,1,0,0,0,30,182,1,0,0,0,32,194,1,0,0,0,34,196,1,0,0,0,36,
        200,1,0,0,0,38,202,1,0,0,0,40,207,1,0,0,0,42,214,1,0,0,0,44,48,3,
        2,1,0,45,48,3,24,12,0,46,48,3,22,11,0,47,44,1,0,0,0,47,45,1,0,0,
        0,47,46,1,0,0,0,48,1,1,0,0,0,49,54,3,4,2,0,50,51,5,19,0,0,51,53,
        3,4,2,0,52,50,1,0,0,0,53,56,1,0,0,0,54,52,1,0,0,0,54,55,1,0,0,0,
        55,3,1,0,0,0,56,54,1,0,0,0,57,62,3,6,3,0,58,59,5,20,0,0,59,61,3,
        6,3,0,60,58,1,0,0,0,61,64,1,0,0,0,62,60,1,0,0,0,62,63,1,0,0,0,63,
        5,1,0,0,0,64,62,1,0,0,0,65,66,5,21,0,0,66,69,3,6,3,0,67,69,3,8,4,
        0,68,65,1,0,0,0,68,67,1,0,0,0,69,7,1,0,0,0,70,76,3,10,5,0,71,72,
        3,10,5,0,72,73,7,0,0,0,73,74,3,10,5,0,74,76,1,0,0,0,75,70,1,0,0,
        0,75,71,1,0,0,0,76,9,1,0,0,0,77,83,3,12,6,0,78,79,3,12,6,0,79,80,
        7,1,0,0,80,81,3,12,6,0,81,83,1,0,0,0,82,77,1,0,0,0,82,78,1,0,0,0,
        83,11,1,0,0,0,84,90,3,14,7,0,85,86,3,14,7,0,86,87,7,2,0,0,87,88,
        3,14,7,0,88,90,1,0,0,0,89,84,1,0,0,0,89,85,1,0,0,0,90,13,1,0,0,0,
        91,96,3,16,8,0,92,93,7,3,0,0,93,95,3,16,8,0,94,92,1,0,0,0,95,98,
        1,0,0,0,96,94,1,0,0,0,96,97,1,0,0,0,97,15,1,0,0,0,98,96,1,0,0,0,
        99,104,3,18,9,0,100,101,7,4,0,0,101,103,3,18,9,0,102,100,1,0,0,0,
        103,106,1,0,0,0,104,102,1,0,0,0,104,105,1,0,0,0,105,17,1,0,0,0,106,
        104,1,0,0,0,107,108,5,2,0,0,108,109,3,0,0,0,109,110,5,3,0,0,110,
        114,1,0,0,0,111,114,3,20,10,0,112,114,3,30,15,0,113,107,1,0,0,0,
        113,111,1,0,0,0,113,112,1,0,0,0,114,19,1,0,0,0,115,124,5,2,0,0,116,
        121,3,0,0,0,117,118,5,30,0,0,118,120,3,0,0,0,119,117,1,0,0,0,120,
        123,1,0,0,0,121,119,1,0,0,0,121,122,1,0,0,0,122,125,1,0,0,0,123,
        121,1,0,0,0,124,116,1,0,0,0,124,125,1,0,0,0,125,126,1,0,0,0,126,
        127,5,3,0,0,127,21,1,0,0,0,128,129,3,26,13,0,129,138,5,2,0,0,130,
        135,3,28,14,0,131,132,5,30,0,0,132,134,3,28,14,0,133,131,1,0,0,0,
        134,137,1,0,0,0,135,133,1,0,0,0,135,136,1,0,0,0,136,139,1,0,0,0,
        137,135,1,0,0,0,138,130,1,0,0,0,138,139,1,0,0,0,139,140,1,0,0,0,
        140,141,5,3,0,0,141,23,1,0,0,0,142,143,7,5,0,0,143,152,5,2,0,0,144,
        149,3,0,0,0,145,146,5,30,0,0,146,148,3,0,0,0,147,145,1,0,0,0,148,
        151,1,0,0,0,149,147,1,0,0,0,149,150,1,0,0,0,150,153,1,0,0,0,151,
        149,1,0,0,0,152,144,1,0,0,0,152,153,1,0,0,0,153,154,1,0,0,0,154,
        171,5,3,0,0,155,156,7,6,0,0,156,167,5,2,0,0,157,158,3,24,12,0,158,
        159,5,30,0,0,159,164,3,24,12,0,160,161,5,30,0,0,161,163,3,24,12,
        0,162,160,1,0,0,0,163,166,1,0,0,0,164,162,1,0,0,0,164,165,1,0,0,
        0,165,168,1,0,0,0,166,164,1,0,0,0,167,157,1,0,0,0,167,168,1,0,0,
        0,168,169,1,0,0,0,169,171,5,3,0,0,170,142,1,0,0,0,170,155,1,0,0,
        0,171,25,1,0,0,0,172,173,7,7,0,0,173,27,1,0,0,0,174,175,3,0,0,0,
        175,29,1,0,0,0,176,183,3,32,16,0,177,183,3,34,17,0,178,183,3,36,
        18,0,179,183,3,40,20,0,180,183,3,42,21,0,181,183,3,38,19,0,182,176,
        1,0,0,0,182,177,1,0,0,0,182,178,1,0,0,0,182,179,1,0,0,0,182,180,
        1,0,0,0,182,181,1,0,0,0,183,31,1,0,0,0,184,186,5,36,0,0,185,184,
        1,0,0,0,185,186,1,0,0,0,186,187,1,0,0,0,187,195,5,61,0,0,188,190,
        5,16,0,0,189,191,5,36,0,0,190,189,1,0,0,0,190,191,1,0,0,0,191,192,
        1,0,0,0,192,193,5,61,0,0,193,195,5,17,0,0,194,185,1,0,0,0,194,188,
        1,0,0,0,195,33,1,0,0,0,196,197,5,6,0,0,197,198,5,61,0,0,198,199,
        5,6,0,0,199,35,1,0,0,0,200,201,5,65,0,0,201,37,1,0,0,0,202,203,5,
        18,0,0,203,204,5,66,0,0,204,205,5,18,0,0,205,39,1,0,0,0,206,208,
        7,8,0,0,207,206,1,0,0,0,207,208,1,0,0,0,208,210,1,0,0,0,209,211,
        5,59,0,0,210,209,1,0,0,0,211,212,1,0,0,0,212,210,1,0,0,0,212,213,
        1,0,0,0,213,41,1,0,0,0,214,215,3,40,20,0,215,217,5,6,0,0,216,218,
        5,59,0,0,217,216,1,0,0,0,218,219,1,0,0,0,219,217,1,0,0,0,219,220,
        1,0,0,0,220,43,1,0,0,0,26,47,54,62,68,75,82,89,96,104,113,121,124,
        135,138,149,152,164,167,170,182,185,190,194,207,212,219
    ];

    private static __ATN: antlr.ATN;
    public static get _ATN(): antlr.ATN {
        if (!ValidationExpressionParser.__ATN) {
            ValidationExpressionParser.__ATN = new antlr.ATNDeserializer().deserialize(ValidationExpressionParser._serializedATN);
        }

        return ValidationExpressionParser.__ATN;
    }


    private static readonly vocabulary = new antlr.Vocabulary(ValidationExpressionParser.literalNames, ValidationExpressionParser.symbolicNames, []);

    public override get vocabulary(): antlr.Vocabulary {
        return ValidationExpressionParser.vocabulary;
    }

    private static readonly decisionsToDFA = ValidationExpressionParser._ATN.decisionToState.map( (ds: antlr.DecisionState, index: number) => new antlr.DFA(ds, index) );
}

export class ExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public orExp(): OrExpContext | null {
        return this.getRuleContext(0, OrExpContext);
    }
    public collectionExp(): CollectionExpContext | null {
        return this.getRuleContext(0, CollectionExpContext);
    }
    public funcExp(): FuncExpContext | null {
        return this.getRuleContext(0, FuncExpContext);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_exp;
    }
}


export class OrExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public andExp(): AndExpContext[];
    public andExp(i: number): AndExpContext | null;
    public andExp(i?: number): AndExpContext[] | AndExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(AndExpContext);
        }

        return this.getRuleContext(i, AndExpContext);
    }
    public OR(): antlr.TerminalNode[];
    public OR(i: number): antlr.TerminalNode | null;
    public OR(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.OR);
    	} else {
    		return this.getToken(ValidationExpressionParser.OR, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_orExp;
    }
}


export class AndExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public notExp(): NotExpContext[];
    public notExp(i: number): NotExpContext | null;
    public notExp(i?: number): NotExpContext[] | NotExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(NotExpContext);
        }

        return this.getRuleContext(i, NotExpContext);
    }
    public AND(): antlr.TerminalNode[];
    public AND(i: number): antlr.TerminalNode | null;
    public AND(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.AND);
    	} else {
    		return this.getToken(ValidationExpressionParser.AND, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_andExp;
    }
}


export class NotExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public NOT(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.NOT, 0);
    }
    public notExp(): NotExpContext | null {
        return this.getRuleContext(0, NotExpContext);
    }
    public eqExp(): EqExpContext | null {
        return this.getRuleContext(0, EqExpContext);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_notExp;
    }
}


export class EqExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public cmpExp(): CmpExpContext[];
    public cmpExp(i: number): CmpExpContext | null;
    public cmpExp(i?: number): CmpExpContext[] | CmpExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(CmpExpContext);
        }

        return this.getRuleContext(i, CmpExpContext);
    }
    public NE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.NE, 0);
    }
    public EQ(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.EQ, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_eqExp;
    }
}


export class CmpExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public cntExp(): CntExpContext[];
    public cntExp(i: number): CntExpContext | null;
    public cntExp(i?: number): CntExpContext[] | CntExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(CntExpContext);
        }

        return this.getRuleContext(i, CntExpContext);
    }
    public LTE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.LTE, 0);
    }
    public GTE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.GTE, 0);
    }
    public LT(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.LT, 0);
    }
    public GT(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.GT, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_cmpExp;
    }
}


export class CntExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public sumExp(): SumExpContext[];
    public sumExp(i: number): SumExpContext | null;
    public sumExp(i?: number): SumExpContext[] | SumExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(SumExpContext);
        }

        return this.getRuleContext(i, SumExpContext);
    }
    public CONTAINS(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.CONTAINS, 0);
    }
    public IN(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.IN, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_cntExp;
    }
}


export class SumExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public prodExp(): ProdExpContext[];
    public prodExp(i: number): ProdExpContext | null;
    public prodExp(i?: number): ProdExpContext[] | ProdExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(ProdExpContext);
        }

        return this.getRuleContext(i, ProdExpContext);
    }
    public PLUS(): antlr.TerminalNode[];
    public PLUS(i: number): antlr.TerminalNode | null;
    public PLUS(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.PLUS);
    	} else {
    		return this.getToken(ValidationExpressionParser.PLUS, i);
    	}
    }
    public MINUS(): antlr.TerminalNode[];
    public MINUS(i: number): antlr.TerminalNode | null;
    public MINUS(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.MINUS);
    	} else {
    		return this.getToken(ValidationExpressionParser.MINUS, i);
    	}
    }
    public CONCAT(): antlr.TerminalNode[];
    public CONCAT(i: number): antlr.TerminalNode | null;
    public CONCAT(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.CONCAT);
    	} else {
    		return this.getToken(ValidationExpressionParser.CONCAT, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_sumExp;
    }
}


export class ProdExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public atomExp(): AtomExpContext[];
    public atomExp(i: number): AtomExpContext | null;
    public atomExp(i?: number): AtomExpContext[] | AtomExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(AtomExpContext);
        }

        return this.getRuleContext(i, AtomExpContext);
    }
    public ASTERISK(): antlr.TerminalNode[];
    public ASTERISK(i: number): antlr.TerminalNode | null;
    public ASTERISK(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.ASTERISK);
    	} else {
    		return this.getToken(ValidationExpressionParser.ASTERISK, i);
    	}
    }
    public SLASH(): antlr.TerminalNode[];
    public SLASH(i: number): antlr.TerminalNode | null;
    public SLASH(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.SLASH);
    	} else {
    		return this.getToken(ValidationExpressionParser.SLASH, i);
    	}
    }
    public MOD(): antlr.TerminalNode[];
    public MOD(i: number): antlr.TerminalNode | null;
    public MOD(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.MOD);
    	} else {
    		return this.getToken(ValidationExpressionParser.MOD, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_prodExp;
    }
}


export class AtomExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public LPAREN(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.LPAREN, 0);
    }
    public exp(): ExpContext | null {
        return this.getRuleContext(0, ExpContext);
    }
    public RPAREN(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.RPAREN, 0);
    }
    public list(): ListContext | null {
        return this.getRuleContext(0, ListContext);
    }
    public value(): ValueContext | null {
        return this.getRuleContext(0, ValueContext);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_atomExp;
    }
}


export class ListContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public LPAREN(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.LPAREN, 0)!;
    }
    public RPAREN(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.RPAREN, 0)!;
    }
    public exp(): ExpContext[];
    public exp(i: number): ExpContext | null;
    public exp(i?: number): ExpContext[] | ExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(ExpContext);
        }

        return this.getRuleContext(i, ExpContext);
    }
    public COMMA(): antlr.TerminalNode[];
    public COMMA(i: number): antlr.TerminalNode | null;
    public COMMA(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.COMMA);
    	} else {
    		return this.getToken(ValidationExpressionParser.COMMA, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_list;
    }
}


export class FuncExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public func(): FuncContext {
        return this.getRuleContext(0, FuncContext)!;
    }
    public LPAREN(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.LPAREN, 0)!;
    }
    public RPAREN(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.RPAREN, 0)!;
    }
    public param(): ParamContext[];
    public param(i: number): ParamContext | null;
    public param(i?: number): ParamContext[] | ParamContext | null {
        if (i === undefined) {
            return this.getRuleContexts(ParamContext);
        }

        return this.getRuleContext(i, ParamContext);
    }
    public COMMA(): antlr.TerminalNode[];
    public COMMA(i: number): antlr.TerminalNode | null;
    public COMMA(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.COMMA);
    	} else {
    		return this.getToken(ValidationExpressionParser.COMMA, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_funcExp;
    }
}


export class CollectionExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public LPAREN(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.LPAREN, 0)!;
    }
    public RPAREN(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.RPAREN, 0)!;
    }
    public LIST(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.LIST, 0);
    }
    public SET(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.SET, 0);
    }
    public exp(): ExpContext[];
    public exp(i: number): ExpContext | null;
    public exp(i?: number): ExpContext[] | ExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(ExpContext);
        }

        return this.getRuleContext(i, ExpContext);
    }
    public COMMA(): antlr.TerminalNode[];
    public COMMA(i: number): antlr.TerminalNode | null;
    public COMMA(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.COMMA);
    	} else {
    		return this.getToken(ValidationExpressionParser.COMMA, i);
    	}
    }
    public UNION(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.UNION, 0);
    }
    public INTERSECTION(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.INTERSECTION, 0);
    }
    public DIFFERENCE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.DIFFERENCE, 0);
    }
    public collectionExp(): CollectionExpContext[];
    public collectionExp(i: number): CollectionExpContext | null;
    public collectionExp(i?: number): CollectionExpContext[] | CollectionExpContext | null {
        if (i === undefined) {
            return this.getRuleContexts(CollectionExpContext);
        }

        return this.getRuleContext(i, CollectionExpContext);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_collectionExp;
    }
}


export class FuncContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public SPECFUNC(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.SPECFUNC, 0);
    }
    public ALPHANUM(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.ALPHANUM, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_func;
    }
}


export class ParamContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public exp(): ExpContext {
        return this.getRuleContext(0, ExpContext)!;
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_param;
    }
}


export class ValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public fieldName(): FieldNameContext | null {
        return this.getRuleContext(0, FieldNameContext);
    }
    public specValue(): SpecValueContext | null {
        return this.getRuleContext(0, SpecValueContext);
    }
    public charValue(): CharValueContext | null {
        return this.getRuleContext(0, CharValueContext);
    }
    public intValue(): IntValueContext | null {
        return this.getRuleContext(0, IntValueContext);
    }
    public floatValue(): FloatValueContext | null {
        return this.getRuleContext(0, FloatValueContext);
    }
    public timeValue(): TimeValueContext | null {
        return this.getRuleContext(0, TimeValueContext);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_value;
    }
}


export class FieldNameContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public FIELD_NAME(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.FIELD_NAME, 0)!;
    }
    public LAST(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.LAST, 0);
    }
    public LBRACKET(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.LBRACKET, 0);
    }
    public RBRACKET(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.RBRACKET, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_fieldName;
    }
}


export class SpecValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public DOT(): antlr.TerminalNode[];
    public DOT(i: number): antlr.TerminalNode | null;
    public DOT(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.DOT);
    	} else {
    		return this.getToken(ValidationExpressionParser.DOT, i);
    	}
    }
    public FIELD_NAME(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.FIELD_NAME, 0)!;
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_specValue;
    }
}


export class CharValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public QUOTED_TERM(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.QUOTED_TERM, 0)!;
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_charValue;
    }
}


export class TimeValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public HASH(): antlr.TerminalNode[];
    public HASH(i: number): antlr.TerminalNode | null;
    public HASH(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.HASH);
    	} else {
    		return this.getToken(ValidationExpressionParser.HASH, i);
    	}
    }
    public ISO_TIMESTAMP(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.ISO_TIMESTAMP, 0)!;
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_timeValue;
    }
}


export class IntValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public DIGIT(): antlr.TerminalNode[];
    public DIGIT(i: number): antlr.TerminalNode | null;
    public DIGIT(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.DIGIT);
    	} else {
    		return this.getToken(ValidationExpressionParser.DIGIT, i);
    	}
    }
    public PLUS(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.PLUS, 0);
    }
    public MINUS(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MINUS, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_intValue;
    }
}


export class FloatValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public intValue(): IntValueContext {
        return this.getRuleContext(0, IntValueContext)!;
    }
    public DOT(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.DOT, 0)!;
    }
    public DIGIT(): antlr.TerminalNode[];
    public DIGIT(i: number): antlr.TerminalNode | null;
    public DIGIT(i?: number): antlr.TerminalNode | null | antlr.TerminalNode[] {
    	if (i === undefined) {
    		return this.getTokens(ValidationExpressionParser.DIGIT);
    	} else {
    		return this.getToken(ValidationExpressionParser.DIGIT, i);
    	}
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_floatValue;
    }
}
