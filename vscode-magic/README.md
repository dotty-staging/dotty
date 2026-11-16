# Magic Language for VS Code

Syntax highlighting for `.magic` files, plus a minimal Language Server
Protocol (LSP) client/server pair that can grow into full language support.

## What is highlighted

The grammar is in `syntaxes/magic.tmLanguage.json`. It follows
`sandbox/magic/syntax-highlighting.md`:

- `#` line comments, nested `#[ ... ]#` block comments, `"""`/`'''` docstrings.
- Interpolated strings: an identifier immediately followed by `"`, `"""`, `'`
  or `'''` (e.g. `i"..."`, `em'''...'''`). Code in `{...}` inside them is
  tokenized as regular code. `{{` and `}}` are literal braces.
- The keyword list from the spec, split into control-flow, import,
  declaration, modifier and symbolic keywords, plus `end` for end markers.
  `self` gets the
  `variable.language` scope (the colour VS Code uses for Python's `self`).
  The soft keywords (`consume`, `erased`, `initially`, `inline`, `lazy`,
  `opaque`, `open`, `private`, `sealed`, `tracked`, `transparent`,
  `update`) are highlighted like regular modifiers for now.
  `:`, `=`, `=>` and `?=>` are scoped as punctuation/assignment, as in
  Python, so the default themes leave them uncolored; `?`, `^`, `<:`, `>:`
  get the keyword color, as do `:=` and compound assignments like `+=`.
  Symbolic keywords only match as whole operator tokens, so `?:` or `^^`
  are not highlighted.
- Newly bound identifiers (`entity.name.*` scopes):
  - after `def` (function colour), after `class`/`object`/`trait`/`enum`/`type`
    (type colour), after `val`/`var` (variable colour);
  - after `case` inside the indented body of an `enum`;
  - at the start of a line on the left of a plain `=` (`x = ...`);
    named arguments `f(name = ...)` and `:=`, `==`, `=>`, `+=` do not count.

Syntax highlighting is purely declarative (TextMate) and does not need the
server. The server in `src/server.ts` only tracks open documents for now.

## Development

```
npm install
npm run compile                      # builds out/extension.js and out/server.js
npm run tokenize -- path/to/File.magic 100-120   # print tokens and scopes for lines 100-120
```

To try it, symlink or copy this folder into `~/.vscode/extensions/`, or
press F5 in VS Code with this folder open to launch an Extension Development
Host. Use "Developer: Inspect Editor Tokens and Scopes" in VS Code to see the
scopes assigned to any token.
