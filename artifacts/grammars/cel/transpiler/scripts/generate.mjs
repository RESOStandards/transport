// Regenerates the committed parsers from the grammars in grammar/.
//
//   npm run generate
//
// The generator is antlr-ng, which is written in TypeScript and needs no Java. Its output is
// committed, so building and testing the package does not run this script.

import { execFileSync } from 'node:child_process';
import { copyFileSync, existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const packageRoot = resolve(dirname(fileURLToPath(import.meta.url)), '..');

// antlr-ng exports neither an entry point nor its package.json, so it is found by walking up the
// node_modules folders from this package. In the monorepo it is hoisted to the root.
const findGeneratorPackage = dir => {
  const candidate = join(dir, 'node_modules', 'antlr-ng', 'package.json');
  if (existsSync(candidate)) return candidate;
  if (dirname(dir) === dir) throw new Error('antlr-ng is not installed. Run npm install first.');
  return findGeneratorPackage(dirname(dir));
};

const generatorPackagePath = findGeneratorPackage(packageRoot);
const generatorPackage = JSON.parse(readFileSync(generatorPackagePath, 'utf8'));
const generatorCli = join(dirname(generatorPackagePath), generatorPackage.bin['antlr-ng']);

// Each target names a grammar file, the grammar name declared inside it and the output folder.
// ANTLR requires the file name to match the grammar name, so each grammar is copied to a
// temporary folder under that name first. This is what lets the ratified copy keep its own file name.
const targets = [
  { grammarFile: 'grammar/ValidationExpression.g4', grammarName: 'ValidationExpression', outputDir: 'src/generated/ve' },
  { grammarFile: 'grammar/CEL.g4', grammarName: 'CEL', outputDir: 'src/generated/cel' },
  {
    grammarFile: 'grammar/ValidationExpression.ratified.g4',
    grammarName: 'ValidationExpression',
    outputDir: 'tests/generated/ratified'
  }
];

const header = grammarFile =>
  [
    `// Generated from ${grammarFile} by antlr-ng ${generatorPackage.version}. Do not edit.`,
    '// To regenerate, run: npm run generate',
    '// @ts-nocheck',
    ''
  ].join('\n');

const generate = ({ grammarFile, grammarName, outputDir }) => {
  const workDir = mkdtempSync(join(tmpdir(), 'validation-expression-generate-'));
  const workGrammar = join(workDir, `${grammarName}.g4`);
  const workOutput = join(workDir, 'out');
  const finalOutput = join(packageRoot, outputDir);

  copyFileSync(join(packageRoot, grammarFile), workGrammar);
  execFileSync(
    process.execPath,
    [generatorCli, '-Dlanguage=TypeScript', '--generate-listener', 'false', '--generate-visitor', 'false', '-o', workOutput, workGrammar],
    { stdio: 'inherit' }
  );

  rmSync(finalOutput, { recursive: true, force: true });
  mkdirSync(finalOutput, { recursive: true });

  const written = readdirSync(workOutput)
    .filter(name => name.endsWith('.ts'))
    .map(name => {
      const source = readFileSync(join(workOutput, name), 'utf8');
      writeFileSync(join(finalOutput, name), header(grammarFile) + source);
      return join(outputDir, name);
    });

  rmSync(workDir, { recursive: true, force: true });
  return written;
};

const written = targets.flatMap(generate);
console.log(`Generated ${written.length} files:\n${written.map(file => `  ${file}`).join('\n')}`);
