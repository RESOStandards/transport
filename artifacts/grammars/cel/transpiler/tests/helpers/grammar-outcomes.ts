/**
 * Runs an input through the parser generated from the ratified grammar and the one generated from the
 * corrected grammar, and names the outcome with the words grammar/DEVIATIONS.md uses.
 */

import { type ANTLRErrorListener, CharStream, CommonTokenStream, PredictionMode, Token } from 'antlr4ng';
import { ValidationExpressionLexer as CorrectedLexer } from '../../src/generated/ve/ValidationExpressionLexer.js';
import { ValidationExpressionParser as CorrectedParser } from '../../src/generated/ve/ValidationExpressionParser.js';
import { ValidationExpressionLexer as RatifiedLexer } from '../generated/ratified/ValidationExpressionLexer.js';
import { ValidationExpressionParser as RatifiedParser } from '../generated/ratified/ValidationExpressionParser.js';

export const OUTCOME_PARSES = 'Parses';
export const OUTCOME_AMBIGUOUS = 'Parses, ambiguous';
export const OUTCOME_STOPS_EARLY = 'Stops early';
export const OUTCOME_SYNTAX_ERROR = 'Syntax error';

export type Outcome = typeof OUTCOME_PARSES | typeof OUTCOME_AMBIGUOUS | typeof OUTCOME_STOPS_EARLY | typeof OUTCOME_SYNTAX_ERROR;

interface Observation {
  readonly syntaxErrors: number;
  readonly ambiguities: number;
  readonly readWholeInput: boolean;
}

const outcomeOf = ({ syntaxErrors, ambiguities, readWholeInput }: Observation): Outcome => {
  if (syntaxErrors > 0) return OUTCOME_SYNTAX_ERROR;
  if (!readWholeInput) return OUTCOME_STOPS_EARLY;
  return ambiguities > 0 ? OUTCOME_AMBIGUOUS : OUTCOME_PARSES;
};

// Counts what one parse reports. The counters are local to the parse.
const createObserver = (): {
  readonly listener: ANTLRErrorListener;
  readonly counts: () => { syntaxErrors: number; ambiguities: number };
} => {
  const counts = { syntaxErrors: 0, ambiguities: 0 };
  const listener: ANTLRErrorListener = {
    syntaxError: () => {
      counts.syntaxErrors += 1;
    },
    reportAmbiguity: () => {
      counts.ambiguities += 1;
    },
    reportAttemptingFullContext: () => undefined,
    reportContextSensitivity: () => undefined
  };
  return { listener, counts: () => counts };
};

/** The outcome under the ratified grammar, started at its top rule `exp`. */
export const ratifiedOutcome = (input: string): Outcome => {
  const observer = createObserver();
  const lexer = new RatifiedLexer(CharStream.fromString(input));
  lexer.removeErrorListeners();
  lexer.addErrorListener(observer.listener);
  const tokens = new CommonTokenStream(lexer);
  const parser = new RatifiedParser(tokens);
  parser.removeErrorListeners();
  parser.addErrorListener(observer.listener);
  // Exact ambiguity detection makes the parser report an input that has two derivations.
  parser.interpreter.predictionMode = PredictionMode.LL_EXACT_AMBIG_DETECTION;
  parser.exp();
  return outcomeOf({ ...observer.counts(), readWholeInput: tokens.LA(1) === Token.EOF });
};

/** The outcome under the corrected grammar, started at its entry rule `expression`. */
export const correctedOutcome = (input: string): Outcome => {
  const observer = createObserver();
  const lexer = new CorrectedLexer(CharStream.fromString(input));
  lexer.removeErrorListeners();
  lexer.addErrorListener(observer.listener);
  const tokens = new CommonTokenStream(lexer);
  const parser = new CorrectedParser(tokens);
  parser.removeErrorListeners();
  parser.addErrorListener(observer.listener);
  parser.interpreter.predictionMode = PredictionMode.LL_EXACT_AMBIG_DETECTION;
  parser.expression();
  return outcomeOf({ ...observer.counts(), readWholeInput: tokens.LA(1) === Token.EOF });
};
