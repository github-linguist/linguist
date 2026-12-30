// Run using vscode-textmate 9.2.0 and vscode-oniguruma 2.0.1.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const tm = require('vscode-textmate');
const onig = require('vscode-oniguruma');

async function main() {
  const wasm = fs.readFileSync(require.resolve('vscode-oniguruma/release/onig.wasm'));
  await onig.loadWASM(wasm.buffer.slice(wasm.byteOffset, wasm.byteOffset + wasm.byteLength));
  const grammarPath = path.join(__dirname, 'grammars/jihoop.tmLanguage.json');
  const registry = new tm.Registry({
    onigLib: Promise.resolve({
      createOnigScanner: patterns => new onig.OnigScanner(patterns),
      createOnigString: text => new onig.OnigString(text),
    }),
    loadGrammar: async scope => scope === 'source.jihoop'
      ? tm.parseRawGrammar(fs.readFileSync(grammarPath, 'utf8'), grammarPath) : null,
  });
  const grammar = await registry.loadGrammar('source.jihoop');
  assert.ok(grammar);
  const lines = [
    '#!/usr/bin/env jihoop',
    '/* outer /* nested */',
    'fn hidden() {} */ fn visible() {}',
    'let raw = `// not a comment',
    'fn hidden() {} `',
    'verified fn range(x: i64) -> i64',
    '    requires x >= 0',
    'let msg = f"{{ {format("/*", 42)} }}"',
    'theorem test(x: Bool) -> x == x by refl',
    'let broken = "unfinished',
    'fn next() {}',
    'let 함수 = 0x2a',
  ];
  let state = tm.INITIAL;
  const tokens = lines.map(line => {
    const result = grammar.tokenizeLine(line, state);
    state = result.ruleStack;
    return result.tokens;
  });
  function has(line, text, scope) {
    const pos = lines[line].indexOf(text);
    assert.ok(pos >= 0, text);
    assert.ok(tokens[line].some(t => t.startIndex <= pos && pos < t.endIndex && t.scopes.includes(scope)),
      `${JSON.stringify(lines[line])}: ${text} should have ${scope}`);
  }
  has(0, '#!', 'comment.line.shebang.jihoop');
  has(1, 'nested', 'comment.block.jihoop');
  has(2, 'hidden', 'comment.block.jihoop');
  has(2, 'visible', 'entity.name.function.jihoop');
  has(3, '//', 'string.quoted.other.raw.jihoop');
  has(4, 'hidden', 'string.quoted.other.raw.jihoop');
  has(5, 'verified', 'storage.modifier.jihoop');
  has(5, 'range', 'entity.name.function.jihoop');
  has(6, 'requires', 'keyword.other.proof.jihoop');
  has(7, '{{', 'constant.character.escape.jihoop');
  has(7, 'format', 'meta.interpolation.jihoop');
  has(7, '/*', 'string.quoted.double.jihoop');
  has(7, '42', 'constant.numeric.jihoop');
  has(8, 'test', 'entity.name.function.jihoop');
  has(8, 'by', 'keyword.other.proof.jihoop');
  has(10, 'next', 'entity.name.function.jihoop');
  has(11, '0x2a', 'constant.numeric.jihoop');
  console.log('Jihoop TextMate smoke test passed (17 assertions on token scopes)');
}
main().catch(error => { console.error(error); process.exitCode = 1; });
