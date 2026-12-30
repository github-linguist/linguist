# Jihoop grammar (fork-local)

This TextMate grammar is hosted here for this fork's local support experiment.
The normal upstream Linguist submission should use a separately maintained
licensed grammar repository and `script/add-grammar`.

Lexical behavior is based on Jihoop's [language reference](https://github.com/jihoop-lang/jihoop/blob/1c4cda0aefc6312245ef0b99ac1099e11597985e/docs/language.md)
and [Jem's syntax highlighter](https://github.com/jihoop-lang/jem/blob/8827b68e18681dbf9291247ea46c82534a25cef0/src/syntax.jhp): nested block comments,
raw backtick strings, interpolated strings, declarations and keywords. This
is an original TextMate implementation under Linguist's MIT license, not a
copy of Jem's Apache-2.0 implementation. It is lexical highlighting, not a parser.

Current Jihoop source uses `.jhp`. The retired Jihoop Script `.jhps` dialect
is not claimed by this registration.

## Validate locally

Linguist's own grammar compiler registers this fork-local path using
`script/grammar-compiler add contrib/jihoop`; no vendored submodule is changed.
The optional TextMate runtime smoke test can be run from the repository root:

```sh
prefix=$(mktemp -d)
npm install --prefix "$prefix" vscode-textmate@9.2.0 vscode-oniguruma@2.0.1
NODE_PATH="$prefix/node_modules" node contrib/jihoop/test.cjs
```

The Linguist classification checks are in `test/test_blob.rb` and the two
original MIT-licensed snippets in `samples/Jihoop/`.
