import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const packageRoot = resolve(dirname(fileURLToPath(import.meta.url)), '..', '..');

export const packagePath = (...segments: ReadonlyArray<string>): string => resolve(packageRoot, ...segments);
