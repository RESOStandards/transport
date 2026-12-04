/**
 * The round trip every Validation Expression has to survive: to CEL, back and to CEL again.
 */

import { expect } from 'vitest';
import { type Expression, celToVe, parseValidationExpression, veToCel } from '../../src/index.js';

export interface RoundTrip {
  readonly ast: Expression;
  readonly cel: string;
  readonly ve: string;
}

/**
 * Checks that an expression becomes CEL, that the CEL reads back into the same syntax tree, that the
 * Validation Expression written from it parses into that tree again, and that it gives the same CEL.
 * Trees are compared, not text.
 */
export const expectRoundTrip = (expression: string): RoundTrip => {
  const forward = veToCel(expression);
  if (!forward.ok) throw new Error(`veToCel failed for ${expression}: ${JSON.stringify(forward.errors)}`);

  const back = celToVe(forward.output);
  if (!back.ok) throw new Error(`celToVe failed for ${forward.output}: ${JSON.stringify(back.errors)}`);
  expect(back.ast, `CEL ${forward.output} reads back as a different tree`).toEqual(forward.ast);

  const reparsed = parseValidationExpression(back.output);
  if (!reparsed.ok) throw new Error(`${back.output} does not parse: ${JSON.stringify(reparsed.errors)}`);
  expect(reparsed.ast, `${back.output} parses as a different tree`).toEqual(forward.ast);

  const again = veToCel(back.output);
  expect(again.ok && again.output, `${back.output} gives different CEL`).toBe(forward.output);

  return { ast: forward.ast, cel: forward.output, ve: back.output };
};
