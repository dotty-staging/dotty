# Scala-to-Magic printer: handoff notes

Context for agents continuing work on the printer that translates Scala to Magic.
The work started in the `dotty` repository, branch `magic-parser`, and moved to
this repository on 2026-11-16 with the same directory layout. The last printer
commit is `8a3e072068`.

## Working conventions

- Commit only when Martin asks. State LLM usage in commit messages (see `AGENTS.md`)
  and end them with the `Co-Authored-By` line for the model in use.
- Martin owns the Magic parser and scanner (`compiler/src/dotty/tools/dotc/magic/Parsers.scala`,
  `Scanners.scala`). Report parser bugs with a suggested fix instead of editing them,
  unless he asks for an edit.
- `tests/pos-magic/test.mc` is Martin's scratch file. Don't modify it. He shows
  hand-written translations there and includes it in his own commits.
- Verify Magic output by parsing only. The Magic typer isn't ready, so don't compile
  `.mc` files past the parser and don't report typer errors.
- Use they/them for Martin.

## Files

- `compiler/src/dotty/tools/dotc/printing/MagicPrinter.scala`: the printer. With
  `fromScala = true` it translates Scala trees; with `fromScala = false` it prints
  Magic trees, which the round-trip tests use.
- `compiler/src/dotty/tools/dotc/printing/MagicPrinterComments.scala`: places source
  comments and answers source-position questions (`continuesLine`, `hasOwnLineCommentBefore`).
- `compiler/src/dotty/tools/dotc/printing/Doc.scala`: the layout tree (`Doc`, `~`,
  `over`, `block`, `firstWidth`, `lastWidth`).
- `compiler/src/dotty/tools/dotc/magic/syntax.md`: the Magic grammar.

## Commands

- `sbt --client tomagic-compiler`: translate `compiler/src/dotty` into
  `tests/pos-magic/dotty` and reparse each translation.
- `sbt --client tomagic-tests`: translate the top-level files of `tests/pos` and
  `tests/run` into `out/magic/tests/...` and reparse them.
- Add `-Ddotty.tomagic.verbose=true` (the value is required) to either command to
  also print `LOST`/`DUP` lines for source comments that seem to be missing or
  duplicated. That check is a heuristic with many false positives.
- `sbt --client "scala3-compiler-nonbootstrapped/testOnly dotty.tools.dotc.printing.MagicPrinterTest"`:
  - `scalaToMagic` compares `tests/scala-to-magic/*.scala` against their `.mc` files
    and writes a `.mc.out` file on a mismatch. To accept the new output, move the
    `.mc.out` over the `.mc`. The test stops at the first differing file, so repeat
    until no `.mc.out` appears.
  - `posMagic` round-trips every `tests/pos-magic/*.mc`.
- To translate a single file: `sbt --client "scalac -Yscala-to-magic <file>.scala"`.
  To check a Magic file: `sbt --client "scalac -Ystop-after:parser <file>.mc"`.

Both conversion commands are defined in `project/Build.scala` (`toMagicCommand`) and
run `compiler/test/dotty/tools/dotc/printing/ScalaToMagicConversion.scala`.

## Baselines (2026-11-17)

- `tomagic-compiler`: files 571, clean 553, untranslatable 18, reparse failures 0, crashes 0.
  The 18 untranslatable files are flagged for secondary constructors. `MagicPrinter.scala`
  itself is flagged only because its string literals contain `{{<`.
- `tomagic-tests`: files 5252, clean 4706, untranslatable 502, reparse failures 30,
  skipped 14 (the Scala parser rejects them), crashes 0.
- Unit tests: `scalaToMagic` and `posMagic` pass.

## Translation and layout rules implemented

- Code that can't be translated is printed as Scala source inside `{{<...>}}`.
  Dropped Scala modifiers go into `#[...]#` comments, which nest. Examples are
  `protected`, `infix` and constructor modifiers, as in
  `class C #[private[C]]# (x: Int)`, since Magic constructors take no modifiers.
- Docstrings: a docstring follows the definition if the definition has no body or the
  whole body was on the definition's line in the Scala source. Otherwise it is the
  first line of the body.
- `val x = e` in a block becomes `x = e` if `x` is a plain identifier with no
  modifiers, annotations or type. In a template, `x = e` would mean a
  `private[this]` val, so templates keep `val`. Blocks inside a line keep their `val`s,
  since `x = e` there would read as a named argument.
- Statements on the same source line are printed on one line, separated by `;`, if both
  fit on one line, the first doesn't end in an inline suite, and they aren't two
  imports. A suite after `:` takes all `;`-separated expressions on its line
  (`Suite ::= ':' {Expr}_';'`), so `if c: a; b` puts `b` in the suite. A block's
  statements are never all joined into one line, because a block in an expression
  must stay multi-line.
- `import p.x` becomes `from p import x` unless the selector is renamed. In Magic, as in
  Scala, `import p.x` would also bind `x`, but in Python it binds `p`; the `from` form
  means the same in both. Exports always use the `from p export ...` form, since Magic
  has no `export p.x`. Scala's `export a as b` for an identifier `a` is untranslatable.
- A colon after text that ends in an operator character or in `_` after an identifier
  character is preceded by a space (`trait Foo__ :`, `x_ : Int`, `??? :`), since Magic,
  like Scala, scans `Foo__:` as a single identifier. Setter names such as `x_=` need this rule.
- A pattern variable whose name is a Magic keyword becomes a bind of `_`:
  `case Pour(from, to)` becomes ``case Pour(_ as `from`, to)``, and `from: T` becomes
  ``(_: T) as `from` ``, since a backquoted name in a pattern is a stable identifier
  (see `bindKeywordVars`).
- Scala's `C.super` becomes `super` if `C` is the innermost enclosing class or object.
  Otherwise it is untranslatable, since Magic's `super[M]` names a parent `M` and Magic
  cannot refer to the super of an outer class.
- Imports of `captureChecking` and `separationChecking` from `language.experimental` are dropped,
  since both checks are always on in Magic. Other selectors of the same import stay.
  Capture sets `T^{a, b}`, which the Scala parser turns into `retains` annotations, are
  printed back as capture sets.
- Scala's given selectors `given` and `given T` become a single `witness *` selector, placed
  last, after a wildcard `*` if there is one: `import p.{x, given T, *}` becomes
  `from .p import x, *, witness *`. Magic has no typed witness selectors, so `given T`
  imports all witnesses of `p`.
- Magic resolves an import source `p` from the root and a relative source `.p` in scope,
  as Scala resolves every import. So Scala imports become relative (`from .collection import
  mutable`), except that `_root_.p` becomes `p`, and that sources starting with `scala`,
  `java` or `javax` stay absolute. A renamed import with a relative source uses the
  `from .p import x as y` form, since `import` takes no relative source.
- Scala's `new C {}` becomes `new C:` followed by `pass`, since Magic's `new C` creates no
  anonymous class. Scala's `new {}` stays `new AnyRef`.
- A Scala class that other compilation units can extend becomes an `open` class, since
  Magic allows extensions in other source files only of `open` classes (checked in `Namer`).
  This excludes traits, enums, case classes (sealed in Magic), abstract classes (printed as
  traits), final and sealed classes, private classes, local classes, and classes that
  are `private[C]` for an enclosing class or object `C` (see `needsOpen`).
- Likewise, Magic allows overrides in other source files only of `open` members (checked in
  `RefChecks`). So in a Scala class or trait that other units can extend, concrete `val`s,
  `lazy val`s, methods and `val` class parameters become `open`, as in `override open def f`
  or `open lazy val x`. This excludes final, private, inline, implicit and given members,
  and `var`s, which cannot be overridden (see `needsOpenMember`).
- Implicit vals, objects and methods become `witness` definitions, where an implicit
  method qualifies only if all its term parameters are implicit. Other implicit methods
  are implicit conversions, which are untranslatable, as are implicit classes.
- Scala's `(implicit ...)` parameter clauses become `(using ...)` clauses. Explicit
  arguments for them stay `f(x)`; Magic would need `f(using x)`, but the printer can't
  tell from the syntax which argument lists are passed to implicit parameters.
- A selection on `new C` or `new C()` puts the instance creation in parentheses,
  `(new C).f`, since Magic reads `new C.f` as an instance of `C.f`. `new C(x).f` stays.
- A postfix operator applied to an infix expression puts the expression in
  parentheses: `0 to 4 by 2 toList` becomes ``(0 `to` 4 `by` 2).toList``.
- Char literals become one-character strings, since Magic has no chars. A selection
  `'a'.toInt` becomes `ord("a")` (from package `magic`), since `"a".toInt` would parse
  the string.
- Long literals `123L` become `(123: Long)`, as float literals become `(1.5: Float)`. In
  patterns they become `123`, since only variables can be typed in Magic patterns.
  Long literals outside the Int range become plain numbers such as `4294967296`, since
  Magic types a whole number literal that does not fit in an Int as a Long.
- Magic has no anonymous givens. An anonymous Scala given gets the name Scala's
  desugarer invents for it (`desugar.inventGivenName`, e.g. `given_Ord_Int`), so
  references to it from other Scala code still resolve.
- Other translations:
  - raw strings become `r"..."`;
  - type projections `A#B` become `(_: A).B`;
  - a block `{ ... }` used as a statement becomes a `local:` block, so that it
    remains a scope of its own;
  - `new { body }` without parents becomes `new:` followed by the body, which takes
    its parent from the expected type as in Scala; an empty `new {}` stays `new AnyRef`;
  - a `final val` with an inferred or literal type becomes an `inline val`, since Magic
    has no `final` and both have a constant type. This is not done for parameters,
    overrides, and right-hand sides that are blocks with statements or instance creations.
    Since Magic has no literal suffixes, `final val x = 1L` becomes `inline val x: Long = 1`,
    whose type Magic narrows to the constant type; other Long literals in the Int range
    and Float literals become ascriptions such as `(1: Long)`, which are not constant;
  - a pair `a -> b` becomes `(a, b)`. In Magic the operand of an infix operation is
    always one argument, so `x op (a, b)` passes a tuple, as Scala's `x op ((a, b))`
    does, which is printed that way. Scala's `x op (a, b)` passes two arguments, unless
    `op` is unary, so it becomes the call `x.op(a, b)`, which Magic tuples automatically
    if `op` is unary. This includes op-assignments: `x += (a, b)` becomes `x.+=(a, b)`;
  - an op-assignment whose operator needs backquotes in Magic, such as `c 🌀= d + d`
    (the scanner rejects supplementary characters), becomes the call ``c.`🌀=`(d + d)``,
    since a backquoted operator is an ordinary infix operator in Magic, with the
    precedence of its first character, not the lowest precedence of op-assignments;
  - a `for ... yield e` whose `e` spans several lines becomes a call of `traverse`
    (in package `magic`), whose body adds `e` to the result with `yield: e`;
  - a postfix match `e.match { cases }` used as an operand becomes `e.matchWith:`
    followed by the cases;
  - multi-line guards become `case p if:` followed by a suite and then `: body`;
  - multi-line comprehensions put each enumerator on its own line;
  - partial-function arguments become `local:` followed by the cases;
  - `try`/`catch` becomes `try`/`except T as id`.
- Module statements: Magic has no `derives`/`uses` clauses or self types in a class
  header. In a translation from Scala, they become statements at the start of the body
  (see `moduleDoc`): `derive Q1, Q2`, then `uses r1, r2`, then `val self: T` for a
  self type, then `private val x: {self} = self` for a named self alias `x =>`. The
  parser gives each reference of a `uses` clause as a separate `UseRef` statement,
  so `statsDoc` joins consecutive `UseRef`s into one `uses` line.

## Open items

- Known parser gaps, to be fixed later: type parameter defaults (`[T = Int]`) and
  several assignees (`a, b := 1, 2`).
- The VS Code extension for `.mc` files is installed as a symlink,
  `~/.vscode/extensions/odersky.magic-lang-0.0.2` -> `vscode-magic/` in this repository.
  Its sources were restored on 2026-11-16 from `dotty/sandbox/magic/vscode-magic`,
  with `.mc` added back to `package.json` and to the grammar's `fileTypes`. They are
  not committed yet. VS Code caches extension manifests by folder timestamp: after
  editing the extension, `touch vscode-magic` and restart VS Code.
- Other notes from the old project (manual compiler classpath, vulpix check files, the
  `Maybe` test variants) are still in the dotty project's Claude memory at
  `~/.claude/projects/-Users-odersky-workspace-dotty/memory/`.
