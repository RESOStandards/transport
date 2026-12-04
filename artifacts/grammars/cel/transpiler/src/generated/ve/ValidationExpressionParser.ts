// Generated from grammar/ValidationExpression.g4 by antlr-ng 1.0.10. Do not edit.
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
    public static readonly COLON = 13;
    public static readonly LBRACKET = 14;
    public static readonly RBRACKET = 15;
    public static readonly HASH = 16;
    public static readonly OR = 17;
    public static readonly AND = 18;
    public static readonly NOT = 19;
    public static readonly EQ = 20;
    public static readonly NE = 21;
    public static readonly LT = 22;
    public static readonly LTE = 23;
    public static readonly GT = 24;
    public static readonly GTE = 25;
    public static readonly CONTAINS = 26;
    public static readonly IN = 27;
    public static readonly COMMA = 28;
    public static readonly PLUS = 29;
    public static readonly MINUS = 30;
    public static readonly MOD = 31;
    public static readonly IIF = 32;
    public static readonly MATCH = 33;
    public static readonly LAST = 34;
    public static readonly LIST = 35;
    public static readonly SET = 36;
    public static readonly DIFFERENCE = 37;
    public static readonly INTERSECTION = 38;
    public static readonly UNION = 39;
    public static readonly TRUE = 40;
    public static readonly FALSE = 41;
    public static readonly EMPTY = 42;
    public static readonly NULL = 43;
    public static readonly TODAY = 44;
    public static readonly NOW = 45;
    public static readonly ENTRY = 46;
    public static readonly OLDVALUE = 47;
    public static readonly UPDATEACTION = 48;
    public static readonly ANY = 49;
    public static readonly MEMBER_LOGIN_ID = 50;
    public static readonly MEMBER_MLS_SECURITY_CLASS = 51;
    public static readonly MEMBER_TYPE = 52;
    public static readonly MEMBER_MLS_ID = 53;
    public static readonly OFFICE_BROKER_MLS_ID = 54;
    public static readonly OFFICE_MLS_ID = 55;
    public static readonly ALPHANUM = 56;
    public static readonly FIELD_NAME = 57;
    public static readonly INTEGER = 58;
    public static readonly DECIMAL = 59;
    public static readonly QUOTED_TERM = 60;
    public static readonly ISO_TIMESTAMP = 61;
    public static readonly ISO_DATE = 62;
    public static readonly SLASH_STAR_COMMENT = 63;
    public static readonly SLASH_SLASH_COMMENT = 64;
    public static readonly WS = 65;
    public static readonly RULE_expression = 0;
    public static readonly RULE_exp = 1;
    public static readonly RULE_orExp = 2;
    public static readonly RULE_andExp = 3;
    public static readonly RULE_notExp = 4;
    public static readonly RULE_eqExp = 5;
    public static readonly RULE_cmpExp = 6;
    public static readonly RULE_cntExp = 7;
    public static readonly RULE_sumExp = 8;
    public static readonly RULE_prodExp = 9;
    public static readonly RULE_atomExp = 10;
    public static readonly RULE_list = 11;
    public static readonly RULE_funcExp = 12;
    public static readonly RULE_collectionExp = 13;
    public static readonly RULE_func = 14;
    public static readonly RULE_param = 15;
    public static readonly RULE_value = 16;
    public static readonly RULE_fieldName = 17;
    public static readonly RULE_fieldIdentifier = 18;
    public static readonly RULE_specValue = 19;
    public static readonly RULE_specOp = 20;
    public static readonly RULE_charValue = 21;
    public static readonly RULE_timeValue = 22;
    public static readonly RULE_intValue = 23;
    public static readonly RULE_floatValue = 24;

    public static readonly literalNames = [
        null, null, "'('", "')'", "'''", "'\"'", "'.'", "'*'", "'/'", "'!'", 
        "'$'", "'^'", "'\\'", "':'", "'['", "']'", "'#'", "'.OR.'", "'.AND.'", 
        "'.NOT.'", "'='", "'!='", "'<'", "'<='", "'>'", "'>='", "'.CONTAINS.'", 
        "'.IN.'", "','", "'+'", "'-'", "'.MOD.'", "'IIF'", "'MATCH'", "'LAST'", 
        "'LIST'", "'SET'", "'DIFFERENCE'", "'INTERSECTION'", "'UNION'", 
        "'TRUE'", "'FALSE'", "'EMPTY'", "'NULL'", "'TODAY'", "'NOW'", "'ENTRY'", 
        "'OLDVALUE'", "'UPDATEACTION'", "'any'", "'MEMBER_LOGIN_ID'", "'MEMBER_MLS_SECURITY_CLASS'", 
        "'MEMBER_TYPE'", "'MEMBER_MLS_ID'", "'OFFICE_BROKER_MLS_ID'", "'OFFICE_MLS_ID'"
    ];

    public static readonly symbolicNames = [
        null, "CONCAT", "LPAREN", "RPAREN", "SQUOTE", "QUOTE", "DOT", "ASTERISK", 
        "SLASH", "EXCLAMATION", "DOLLAR", "CARET", "BACKSLASH", "COLON", 
        "LBRACKET", "RBRACKET", "HASH", "OR", "AND", "NOT", "EQ", "NE", 
        "LT", "LTE", "GT", "GTE", "CONTAINS", "IN", "COMMA", "PLUS", "MINUS", 
        "MOD", "IIF", "MATCH", "LAST", "LIST", "SET", "DIFFERENCE", "INTERSECTION", 
        "UNION", "TRUE", "FALSE", "EMPTY", "NULL", "TODAY", "NOW", "ENTRY", 
        "OLDVALUE", "UPDATEACTION", "ANY", "MEMBER_LOGIN_ID", "MEMBER_MLS_SECURITY_CLASS", 
        "MEMBER_TYPE", "MEMBER_MLS_ID", "OFFICE_BROKER_MLS_ID", "OFFICE_MLS_ID", 
        "ALPHANUM", "FIELD_NAME", "INTEGER", "DECIMAL", "QUOTED_TERM", "ISO_TIMESTAMP", 
        "ISO_DATE", "SLASH_STAR_COMMENT", "SLASH_SLASH_COMMENT", "WS"
    ];
    public static readonly ruleNames = [
        "expression", "exp", "orExp", "andExp", "notExp", "eqExp", "cmpExp", 
        "cntExp", "sumExp", "prodExp", "atomExp", "list", "funcExp", "collectionExp", 
        "func", "param", "value", "fieldName", "fieldIdentifier", "specValue", 
        "specOp", "charValue", "timeValue", "intValue", "floatValue",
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
    public expression(): ExpressionContext {
        let localContext = new ExpressionContext(this.context, this.state);
        this.enterRule(localContext, 0, ValidationExpressionParser.RULE_expression);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 50;
            this.exp();
            this.state = 51;
            this.match(ValidationExpressionParser.EOF);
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
    public exp(): ExpContext {
        let localContext = new ExpContext(this.context, this.state);
        this.enterRule(localContext, 2, ValidationExpressionParser.RULE_exp);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 53;
            this.orExp();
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
        this.enterRule(localContext, 4, ValidationExpressionParser.RULE_orExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 55;
            this.andExp();
            this.state = 60;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while (_la === 17) {
                {
                {
                this.state = 56;
                this.match(ValidationExpressionParser.OR);
                this.state = 57;
                this.andExp();
                }
                }
                this.state = 62;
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
        this.enterRule(localContext, 6, ValidationExpressionParser.RULE_andExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 63;
            this.notExp();
            this.state = 68;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while (_la === 18) {
                {
                {
                this.state = 64;
                this.match(ValidationExpressionParser.AND);
                this.state = 65;
                this.notExp();
                }
                }
                this.state = 70;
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
        this.enterRule(localContext, 8, ValidationExpressionParser.RULE_notExp);
        try {
            this.state = 74;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.NOT:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 71;
                this.match(ValidationExpressionParser.NOT);
                this.state = 72;
                this.notExp();
                }
                break;
            case ValidationExpressionParser.LPAREN:
            case ValidationExpressionParser.DOT:
            case ValidationExpressionParser.LBRACKET:
            case ValidationExpressionParser.PLUS:
            case ValidationExpressionParser.MINUS:
            case ValidationExpressionParser.IIF:
            case ValidationExpressionParser.MATCH:
            case ValidationExpressionParser.LAST:
            case ValidationExpressionParser.LIST:
            case ValidationExpressionParser.SET:
            case ValidationExpressionParser.DIFFERENCE:
            case ValidationExpressionParser.INTERSECTION:
            case ValidationExpressionParser.UNION:
            case ValidationExpressionParser.ALPHANUM:
            case ValidationExpressionParser.FIELD_NAME:
            case ValidationExpressionParser.INTEGER:
            case ValidationExpressionParser.DECIMAL:
            case ValidationExpressionParser.QUOTED_TERM:
            case ValidationExpressionParser.ISO_TIMESTAMP:
            case ValidationExpressionParser.ISO_DATE:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 73;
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
        this.enterRule(localContext, 10, ValidationExpressionParser.RULE_eqExp);
        let _la: number;
        try {
            this.state = 81;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 3, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 76;
                this.cmpExp();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 77;
                this.cmpExp();
                this.state = 78;
                _la = this.tokenStream.LA(1);
                if(!(_la === 20 || _la === 21)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 79;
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
        this.enterRule(localContext, 12, ValidationExpressionParser.RULE_cmpExp);
        let _la: number;
        try {
            this.state = 88;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 4, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 83;
                this.cntExp();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 84;
                this.cntExp();
                this.state = 85;
                _la = this.tokenStream.LA(1);
                if(!((((_la) & ~0x1F) === 0 && ((1 << _la) & 62914560) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 86;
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
        this.enterRule(localContext, 14, ValidationExpressionParser.RULE_cntExp);
        let _la: number;
        try {
            this.state = 95;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 5, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 90;
                this.sumExp();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 91;
                this.sumExp();
                this.state = 92;
                _la = this.tokenStream.LA(1);
                if(!(_la === 26 || _la === 27)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 93;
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
        this.enterRule(localContext, 16, ValidationExpressionParser.RULE_sumExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 97;
            this.prodExp();
            this.state = 102;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while ((((_la) & ~0x1F) === 0 && ((1 << _la) & 1610612738) !== 0)) {
                {
                {
                this.state = 98;
                _la = this.tokenStream.LA(1);
                if(!((((_la) & ~0x1F) === 0 && ((1 << _la) & 1610612738) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 99;
                this.prodExp();
                }
                }
                this.state = 104;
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
        this.enterRule(localContext, 18, ValidationExpressionParser.RULE_prodExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 105;
            this.atomExp();
            this.state = 110;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            while ((((_la) & ~0x1F) === 0 && ((1 << _la) & 2147484032) !== 0)) {
                {
                {
                this.state = 106;
                _la = this.tokenStream.LA(1);
                if(!((((_la) & ~0x1F) === 0 && ((1 << _la) & 2147484032) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 107;
                this.atomExp();
                }
                }
                this.state = 112;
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
        this.enterRule(localContext, 20, ValidationExpressionParser.RULE_atomExp);
        try {
            this.state = 121;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 8, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 113;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 114;
                this.exp();
                this.state = 115;
                this.match(ValidationExpressionParser.RPAREN);
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 117;
                this.list();
                }
                break;
            case 3:
                this.enterOuterAlt(localContext, 3);
                {
                this.state = 118;
                this.funcExp();
                }
                break;
            case 4:
                this.enterOuterAlt(localContext, 4);
                {
                this.state = 119;
                this.collectionExp();
                }
                break;
            case 5:
                this.enterOuterAlt(localContext, 5);
                {
                this.state = 120;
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
        this.enterRule(localContext, 22, ValidationExpressionParser.RULE_list);
        let _la: number;
        try {
            this.state = 138;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 10, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 123;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 124;
                this.match(ValidationExpressionParser.RPAREN);
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 125;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 126;
                this.exp();
                this.state = 127;
                this.match(ValidationExpressionParser.COMMA);
                this.state = 128;
                this.exp();
                this.state = 133;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                while (_la === 28) {
                    {
                    {
                    this.state = 129;
                    this.match(ValidationExpressionParser.COMMA);
                    this.state = 130;
                    this.exp();
                    }
                    }
                    this.state = 135;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                }
                this.state = 136;
                this.match(ValidationExpressionParser.RPAREN);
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
    public funcExp(): FuncExpContext {
        let localContext = new FuncExpContext(this.context, this.state);
        this.enterRule(localContext, 24, ValidationExpressionParser.RULE_funcExp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 140;
            this.func();
            this.state = 141;
            this.match(ValidationExpressionParser.LPAREN);
            this.state = 150;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            if ((((_la) & ~0x1F) === 0 && ((1 << _la) & 1611153476) !== 0) || ((((_la - 32)) & ~0x1F) === 0 && ((1 << (_la - 32)) & 2130706687) !== 0)) {
                {
                this.state = 142;
                this.param();
                this.state = 147;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                while (_la === 28) {
                    {
                    {
                    this.state = 143;
                    this.match(ValidationExpressionParser.COMMA);
                    this.state = 144;
                    this.param();
                    }
                    }
                    this.state = 149;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                }
                }
            }

            this.state = 152;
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
        this.enterRule(localContext, 26, ValidationExpressionParser.RULE_collectionExp);
        let _la: number;
        try {
            this.state = 182;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.LIST:
            case ValidationExpressionParser.SET:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 154;
                _la = this.tokenStream.LA(1);
                if(!(_la === 35 || _la === 36)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 155;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 164;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if ((((_la) & ~0x1F) === 0 && ((1 << _la) & 1611153476) !== 0) || ((((_la - 32)) & ~0x1F) === 0 && ((1 << (_la - 32)) & 2130706687) !== 0)) {
                    {
                    this.state = 156;
                    this.exp();
                    this.state = 161;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                    while (_la === 28) {
                        {
                        {
                        this.state = 157;
                        this.match(ValidationExpressionParser.COMMA);
                        this.state = 158;
                        this.exp();
                        }
                        }
                        this.state = 163;
                        this.errorHandler.sync(this);
                        _la = this.tokenStream.LA(1);
                    }
                    }
                }

                this.state = 166;
                this.match(ValidationExpressionParser.RPAREN);
                }
                break;
            case ValidationExpressionParser.DIFFERENCE:
            case ValidationExpressionParser.INTERSECTION:
            case ValidationExpressionParser.UNION:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 167;
                _la = this.tokenStream.LA(1);
                if(!(((((_la - 37)) & ~0x1F) === 0 && ((1 << (_la - 37)) & 7) !== 0))) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                this.state = 168;
                this.match(ValidationExpressionParser.LPAREN);
                this.state = 179;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if ((((_la) & ~0x1F) === 0 && ((1 << _la) & 1611153476) !== 0) || ((((_la - 32)) & ~0x1F) === 0 && ((1 << (_la - 32)) & 2130706687) !== 0)) {
                    {
                    this.state = 169;
                    this.exp();
                    this.state = 170;
                    this.match(ValidationExpressionParser.COMMA);
                    this.state = 171;
                    this.exp();
                    this.state = 176;
                    this.errorHandler.sync(this);
                    _la = this.tokenStream.LA(1);
                    while (_la === 28) {
                        {
                        {
                        this.state = 172;
                        this.match(ValidationExpressionParser.COMMA);
                        this.state = 173;
                        this.exp();
                        }
                        }
                        this.state = 178;
                        this.errorHandler.sync(this);
                        _la = this.tokenStream.LA(1);
                    }
                    }
                }

                this.state = 181;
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
        this.enterRule(localContext, 28, ValidationExpressionParser.RULE_func);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 184;
            _la = this.tokenStream.LA(1);
            if(!(((((_la - 32)) & ~0x1F) === 0 && ((1 << (_la - 32)) & 16777219) !== 0))) {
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
        this.enterRule(localContext, 30, ValidationExpressionParser.RULE_param);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 186;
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
        this.enterRule(localContext, 32, ValidationExpressionParser.RULE_value);
        try {
            this.state = 194;
            this.errorHandler.sync(this);
            switch (this.interpreter.adaptivePredict(this.tokenStream, 18, this.context) ) {
            case 1:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 188;
                this.fieldName();
                }
                break;
            case 2:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 189;
                this.specValue();
                }
                break;
            case 3:
                this.enterOuterAlt(localContext, 3);
                {
                this.state = 190;
                this.charValue();
                }
                break;
            case 4:
                this.enterOuterAlt(localContext, 4);
                {
                this.state = 191;
                this.intValue();
                }
                break;
            case 5:
                this.enterOuterAlt(localContext, 5);
                {
                this.state = 192;
                this.floatValue();
                }
                break;
            case 6:
                this.enterOuterAlt(localContext, 6);
                {
                this.state = 193;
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
        this.enterRule(localContext, 34, ValidationExpressionParser.RULE_fieldName);
        let _la: number;
        try {
            this.state = 207;
            this.errorHandler.sync(this);
            switch (this.tokenStream.LA(1)) {
            case ValidationExpressionParser.LAST:
            case ValidationExpressionParser.ALPHANUM:
            case ValidationExpressionParser.FIELD_NAME:
                this.enterOuterAlt(localContext, 1);
                {
                this.state = 197;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if (_la === 34) {
                    {
                    this.state = 196;
                    this.match(ValidationExpressionParser.LAST);
                    }
                }

                this.state = 199;
                this.fieldIdentifier();
                }
                break;
            case ValidationExpressionParser.LBRACKET:
                this.enterOuterAlt(localContext, 2);
                {
                this.state = 200;
                this.match(ValidationExpressionParser.LBRACKET);
                this.state = 202;
                this.errorHandler.sync(this);
                _la = this.tokenStream.LA(1);
                if (_la === 34) {
                    {
                    this.state = 201;
                    this.match(ValidationExpressionParser.LAST);
                    }
                }

                this.state = 204;
                this.fieldIdentifier();
                this.state = 205;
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
    public fieldIdentifier(): FieldIdentifierContext {
        let localContext = new FieldIdentifierContext(this.context, this.state);
        this.enterRule(localContext, 36, ValidationExpressionParser.RULE_fieldIdentifier);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 209;
            _la = this.tokenStream.LA(1);
            if(!(_la === 56 || _la === 57)) {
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
    public specValue(): SpecValueContext {
        let localContext = new SpecValueContext(this.context, this.state);
        this.enterRule(localContext, 38, ValidationExpressionParser.RULE_specValue);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 211;
            this.match(ValidationExpressionParser.DOT);
            this.state = 212;
            this.specOp();
            this.state = 213;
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
    public specOp(): SpecOpContext {
        let localContext = new SpecOpContext(this.context, this.state);
        this.enterRule(localContext, 40, ValidationExpressionParser.RULE_specOp);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 215;
            _la = this.tokenStream.LA(1);
            if(!(((((_la - 40)) & ~0x1F) === 0 && ((1 << (_la - 40)) & 65527) !== 0))) {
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
    public charValue(): CharValueContext {
        let localContext = new CharValueContext(this.context, this.state);
        this.enterRule(localContext, 42, ValidationExpressionParser.RULE_charValue);
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 217;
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
        this.enterRule(localContext, 44, ValidationExpressionParser.RULE_timeValue);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 219;
            _la = this.tokenStream.LA(1);
            if(!(_la === 61 || _la === 62)) {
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
    public intValue(): IntValueContext {
        let localContext = new IntValueContext(this.context, this.state);
        this.enterRule(localContext, 46, ValidationExpressionParser.RULE_intValue);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 222;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            if (_la === 29 || _la === 30) {
                {
                this.state = 221;
                _la = this.tokenStream.LA(1);
                if(!(_la === 29 || _la === 30)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                }
            }

            this.state = 224;
            this.match(ValidationExpressionParser.INTEGER);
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
        this.enterRule(localContext, 48, ValidationExpressionParser.RULE_floatValue);
        let _la: number;
        try {
            this.enterOuterAlt(localContext, 1);
            {
            this.state = 227;
            this.errorHandler.sync(this);
            _la = this.tokenStream.LA(1);
            if (_la === 29 || _la === 30) {
                {
                this.state = 226;
                _la = this.tokenStream.LA(1);
                if(!(_la === 29 || _la === 30)) {
                this.errorHandler.recoverInline(this);
                }
                else {
                    this.errorHandler.reportMatch(this);
                    this.consume();
                }
                }
            }

            this.state = 229;
            this.match(ValidationExpressionParser.DECIMAL);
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
        4,1,65,232,2,0,7,0,2,1,7,1,2,2,7,2,2,3,7,3,2,4,7,4,2,5,7,5,2,6,7,
        6,2,7,7,7,2,8,7,8,2,9,7,9,2,10,7,10,2,11,7,11,2,12,7,12,2,13,7,13,
        2,14,7,14,2,15,7,15,2,16,7,16,2,17,7,17,2,18,7,18,2,19,7,19,2,20,
        7,20,2,21,7,21,2,22,7,22,2,23,7,23,2,24,7,24,1,0,1,0,1,0,1,1,1,1,
        1,2,1,2,1,2,5,2,59,8,2,10,2,12,2,62,9,2,1,3,1,3,1,3,5,3,67,8,3,10,
        3,12,3,70,9,3,1,4,1,4,1,4,3,4,75,8,4,1,5,1,5,1,5,1,5,1,5,3,5,82,
        8,5,1,6,1,6,1,6,1,6,1,6,3,6,89,8,6,1,7,1,7,1,7,1,7,1,7,3,7,96,8,
        7,1,8,1,8,1,8,5,8,101,8,8,10,8,12,8,104,9,8,1,9,1,9,1,9,5,9,109,
        8,9,10,9,12,9,112,9,9,1,10,1,10,1,10,1,10,1,10,1,10,1,10,1,10,3,
        10,122,8,10,1,11,1,11,1,11,1,11,1,11,1,11,1,11,1,11,5,11,132,8,11,
        10,11,12,11,135,9,11,1,11,1,11,3,11,139,8,11,1,12,1,12,1,12,1,12,
        1,12,5,12,146,8,12,10,12,12,12,149,9,12,3,12,151,8,12,1,12,1,12,
        1,13,1,13,1,13,1,13,1,13,5,13,160,8,13,10,13,12,13,163,9,13,3,13,
        165,8,13,1,13,1,13,1,13,1,13,1,13,1,13,1,13,1,13,5,13,175,8,13,10,
        13,12,13,178,9,13,3,13,180,8,13,1,13,3,13,183,8,13,1,14,1,14,1,15,
        1,15,1,16,1,16,1,16,1,16,1,16,1,16,3,16,195,8,16,1,17,3,17,198,8,
        17,1,17,1,17,1,17,3,17,203,8,17,1,17,1,17,1,17,3,17,208,8,17,1,18,
        1,18,1,19,1,19,1,19,1,19,1,20,1,20,1,21,1,21,1,22,1,22,1,23,3,23,
        223,8,23,1,23,1,23,1,24,3,24,228,8,24,1,24,1,24,1,24,0,0,25,0,2,
        4,6,8,10,12,14,16,18,20,22,24,26,28,30,32,34,36,38,40,42,44,46,48,
        0,12,1,0,20,21,1,0,22,25,1,0,26,27,2,0,1,1,29,30,2,0,7,8,31,31,1,
        0,35,36,1,0,37,39,2,0,32,33,56,56,1,0,56,57,2,0,40,42,44,55,1,0,
        61,62,1,0,29,30,237,0,50,1,0,0,0,2,53,1,0,0,0,4,55,1,0,0,0,6,63,
        1,0,0,0,8,74,1,0,0,0,10,81,1,0,0,0,12,88,1,0,0,0,14,95,1,0,0,0,16,
        97,1,0,0,0,18,105,1,0,0,0,20,121,1,0,0,0,22,138,1,0,0,0,24,140,1,
        0,0,0,26,182,1,0,0,0,28,184,1,0,0,0,30,186,1,0,0,0,32,194,1,0,0,
        0,34,207,1,0,0,0,36,209,1,0,0,0,38,211,1,0,0,0,40,215,1,0,0,0,42,
        217,1,0,0,0,44,219,1,0,0,0,46,222,1,0,0,0,48,227,1,0,0,0,50,51,3,
        2,1,0,51,52,5,0,0,1,52,1,1,0,0,0,53,54,3,4,2,0,54,3,1,0,0,0,55,60,
        3,6,3,0,56,57,5,17,0,0,57,59,3,6,3,0,58,56,1,0,0,0,59,62,1,0,0,0,
        60,58,1,0,0,0,60,61,1,0,0,0,61,5,1,0,0,0,62,60,1,0,0,0,63,68,3,8,
        4,0,64,65,5,18,0,0,65,67,3,8,4,0,66,64,1,0,0,0,67,70,1,0,0,0,68,
        66,1,0,0,0,68,69,1,0,0,0,69,7,1,0,0,0,70,68,1,0,0,0,71,72,5,19,0,
        0,72,75,3,8,4,0,73,75,3,10,5,0,74,71,1,0,0,0,74,73,1,0,0,0,75,9,
        1,0,0,0,76,82,3,12,6,0,77,78,3,12,6,0,78,79,7,0,0,0,79,80,3,12,6,
        0,80,82,1,0,0,0,81,76,1,0,0,0,81,77,1,0,0,0,82,11,1,0,0,0,83,89,
        3,14,7,0,84,85,3,14,7,0,85,86,7,1,0,0,86,87,3,14,7,0,87,89,1,0,0,
        0,88,83,1,0,0,0,88,84,1,0,0,0,89,13,1,0,0,0,90,96,3,16,8,0,91,92,
        3,16,8,0,92,93,7,2,0,0,93,94,3,16,8,0,94,96,1,0,0,0,95,90,1,0,0,
        0,95,91,1,0,0,0,96,15,1,0,0,0,97,102,3,18,9,0,98,99,7,3,0,0,99,101,
        3,18,9,0,100,98,1,0,0,0,101,104,1,0,0,0,102,100,1,0,0,0,102,103,
        1,0,0,0,103,17,1,0,0,0,104,102,1,0,0,0,105,110,3,20,10,0,106,107,
        7,4,0,0,107,109,3,20,10,0,108,106,1,0,0,0,109,112,1,0,0,0,110,108,
        1,0,0,0,110,111,1,0,0,0,111,19,1,0,0,0,112,110,1,0,0,0,113,114,5,
        2,0,0,114,115,3,2,1,0,115,116,5,3,0,0,116,122,1,0,0,0,117,122,3,
        22,11,0,118,122,3,24,12,0,119,122,3,26,13,0,120,122,3,32,16,0,121,
        113,1,0,0,0,121,117,1,0,0,0,121,118,1,0,0,0,121,119,1,0,0,0,121,
        120,1,0,0,0,122,21,1,0,0,0,123,124,5,2,0,0,124,139,5,3,0,0,125,126,
        5,2,0,0,126,127,3,2,1,0,127,128,5,28,0,0,128,133,3,2,1,0,129,130,
        5,28,0,0,130,132,3,2,1,0,131,129,1,0,0,0,132,135,1,0,0,0,133,131,
        1,0,0,0,133,134,1,0,0,0,134,136,1,0,0,0,135,133,1,0,0,0,136,137,
        5,3,0,0,137,139,1,0,0,0,138,123,1,0,0,0,138,125,1,0,0,0,139,23,1,
        0,0,0,140,141,3,28,14,0,141,150,5,2,0,0,142,147,3,30,15,0,143,144,
        5,28,0,0,144,146,3,30,15,0,145,143,1,0,0,0,146,149,1,0,0,0,147,145,
        1,0,0,0,147,148,1,0,0,0,148,151,1,0,0,0,149,147,1,0,0,0,150,142,
        1,0,0,0,150,151,1,0,0,0,151,152,1,0,0,0,152,153,5,3,0,0,153,25,1,
        0,0,0,154,155,7,5,0,0,155,164,5,2,0,0,156,161,3,2,1,0,157,158,5,
        28,0,0,158,160,3,2,1,0,159,157,1,0,0,0,160,163,1,0,0,0,161,159,1,
        0,0,0,161,162,1,0,0,0,162,165,1,0,0,0,163,161,1,0,0,0,164,156,1,
        0,0,0,164,165,1,0,0,0,165,166,1,0,0,0,166,183,5,3,0,0,167,168,7,
        6,0,0,168,179,5,2,0,0,169,170,3,2,1,0,170,171,5,28,0,0,171,176,3,
        2,1,0,172,173,5,28,0,0,173,175,3,2,1,0,174,172,1,0,0,0,175,178,1,
        0,0,0,176,174,1,0,0,0,176,177,1,0,0,0,177,180,1,0,0,0,178,176,1,
        0,0,0,179,169,1,0,0,0,179,180,1,0,0,0,180,181,1,0,0,0,181,183,5,
        3,0,0,182,154,1,0,0,0,182,167,1,0,0,0,183,27,1,0,0,0,184,185,7,7,
        0,0,185,29,1,0,0,0,186,187,3,2,1,0,187,31,1,0,0,0,188,195,3,34,17,
        0,189,195,3,38,19,0,190,195,3,42,21,0,191,195,3,46,23,0,192,195,
        3,48,24,0,193,195,3,44,22,0,194,188,1,0,0,0,194,189,1,0,0,0,194,
        190,1,0,0,0,194,191,1,0,0,0,194,192,1,0,0,0,194,193,1,0,0,0,195,
        33,1,0,0,0,196,198,5,34,0,0,197,196,1,0,0,0,197,198,1,0,0,0,198,
        199,1,0,0,0,199,208,3,36,18,0,200,202,5,14,0,0,201,203,5,34,0,0,
        202,201,1,0,0,0,202,203,1,0,0,0,203,204,1,0,0,0,204,205,3,36,18,
        0,205,206,5,15,0,0,206,208,1,0,0,0,207,197,1,0,0,0,207,200,1,0,0,
        0,208,35,1,0,0,0,209,210,7,8,0,0,210,37,1,0,0,0,211,212,5,6,0,0,
        212,213,3,40,20,0,213,214,5,6,0,0,214,39,1,0,0,0,215,216,7,9,0,0,
        216,41,1,0,0,0,217,218,5,60,0,0,218,43,1,0,0,0,219,220,7,10,0,0,
        220,45,1,0,0,0,221,223,7,11,0,0,222,221,1,0,0,0,222,223,1,0,0,0,
        223,224,1,0,0,0,224,225,5,58,0,0,225,47,1,0,0,0,226,228,7,11,0,0,
        227,226,1,0,0,0,227,228,1,0,0,0,228,229,1,0,0,0,229,230,5,59,0,0,
        230,49,1,0,0,0,24,60,68,74,81,88,95,102,110,121,133,138,147,150,
        161,164,176,179,182,194,197,202,207,222,227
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

export class ExpressionContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public exp(): ExpContext {
        return this.getRuleContext(0, ExpContext)!;
    }
    public EOF(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.EOF, 0)!;
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_expression;
    }
}


export class ExpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public orExp(): OrExpContext {
        return this.getRuleContext(0, OrExpContext)!;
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
    public funcExp(): FuncExpContext | null {
        return this.getRuleContext(0, FuncExpContext);
    }
    public collectionExp(): CollectionExpContext | null {
        return this.getRuleContext(0, CollectionExpContext);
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
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_collectionExp;
    }
}


export class FuncContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public IIF(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.IIF, 0);
    }
    public MATCH(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MATCH, 0);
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
    public fieldIdentifier(): FieldIdentifierContext {
        return this.getRuleContext(0, FieldIdentifierContext)!;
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


export class FieldIdentifierContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public ALPHANUM(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.ALPHANUM, 0);
    }
    public FIELD_NAME(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.FIELD_NAME, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_fieldIdentifier;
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
    public specOp(): SpecOpContext {
        return this.getRuleContext(0, SpecOpContext)!;
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_specValue;
    }
}


export class SpecOpContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public EMPTY(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.EMPTY, 0);
    }
    public TRUE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.TRUE, 0);
    }
    public FALSE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.FALSE, 0);
    }
    public TODAY(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.TODAY, 0);
    }
    public NOW(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.NOW, 0);
    }
    public ENTRY(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.ENTRY, 0);
    }
    public OLDVALUE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.OLDVALUE, 0);
    }
    public MEMBER_LOGIN_ID(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MEMBER_LOGIN_ID, 0);
    }
    public MEMBER_MLS_SECURITY_CLASS(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MEMBER_MLS_SECURITY_CLASS, 0);
    }
    public MEMBER_TYPE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MEMBER_TYPE, 0);
    }
    public MEMBER_MLS_ID(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MEMBER_MLS_ID, 0);
    }
    public OFFICE_BROKER_MLS_ID(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.OFFICE_BROKER_MLS_ID, 0);
    }
    public OFFICE_MLS_ID(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.OFFICE_MLS_ID, 0);
    }
    public UPDATEACTION(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.UPDATEACTION, 0);
    }
    public ANY(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.ANY, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_specOp;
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
    public ISO_TIMESTAMP(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.ISO_TIMESTAMP, 0);
    }
    public ISO_DATE(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.ISO_DATE, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_timeValue;
    }
}


export class IntValueContext extends antlr.ParserRuleContext {
    public constructor(parent: antlr.ParserRuleContext | null, invokingState: number) {
        super(parent, invokingState);
    }
    public INTEGER(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.INTEGER, 0)!;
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
    public DECIMAL(): antlr.TerminalNode {
        return this.getToken(ValidationExpressionParser.DECIMAL, 0)!;
    }
    public PLUS(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.PLUS, 0);
    }
    public MINUS(): antlr.TerminalNode | null {
        return this.getToken(ValidationExpressionParser.MINUS, 0);
    }
    public override get ruleIndex(): number {
        return ValidationExpressionParser.RULE_floatValue;
    }
}
