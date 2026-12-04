# The Magic compiler

This directory holds the Scala 3 compiler and its tests translated to Magic. The
sources in `src/` and `test/` are generated: they are the Magic translations of the
Scala sources in `compiler/src/dotty` and `compiler/test/dotty`, and every translation
run deletes and rewrites them. Fix the translator or the Scala sources instead of
editing them.

All commands below are sbt commands. They work from any sbt project, since they name
their projects explicitly. With `sbt --client`, run them as, for example,
`sbt --client bootstrap-magic-compiler`.

## Translating Scala to Magic

`tomagic-compiler` translates the compiler sources in `compiler/src/dotty` to
`magic-compiler/src/dotty`, and the compiler tests in `compiler/test/dotty` to
`magic-compiler/test/dotty`. The translation of a source goes to the directory of its
package, since Magic derives the package of a source from its directory. A Scala
source that defines a class or object and other top-level definitions may be split
into several Magic sources. The translation knows about all sources, so it can
redirect references to definitions that moved, and it adds `open` only to classes
that another source extends and to members that another source overrides.

`tomagic-tests` translates the tests in `tests/pos` and `tests/run` to `out/magic`,
each file on its own.

Both commands report on each source that is not translated cleanly:

- `CRASH`: the translator threw an exception.
- `SKIP`: the Scala source does not parse.
- `UNTRANSLATABLE`: the translation has parts with no Magic equivalent, which are
  printed in Scala syntax between `{{<` and `>}}`.
- `FAIL`: the translation does not parse as Magic.

They end with a summary line with the number of files in each category. Add
`-Ddotty.tomagic.verbose=true` to also report comments that may have been lost
(`LOST`) or duplicated (`DUP`); this check is a heuristic with false positives.

To translate a single file and see the result, run the compiler with
`-Yscala-to-magic`, as in `scalac -Yscala-to-magic Foo.scala`.

## Compiling the Magic compiler

`gen-magic-compiler` translates the compiler and then compiles the translation from
scratch, which is the project `magic-compiler`. Its sources are the Magic translations
together with the parts of the compiler that are not translated: the Java sources, the
sources in `compiler/src/scala`, and the scalajs-ir sources. They are compiled by the
non-bootstrapped Scala compiler, the same one that compiles the bootstrapped Scala 3
compiler. The output goes to `magic-compiler/target/magic-compiler`.

`magic-compiler/compile`, and every command that needs the Magic compiler, keeps the
translation up to date: If a Scala source in `compiler/src/dotty` or `compiler/test/dotty`
changed since the last translation, it runs `tomagic-compiler` first. It compiles
incrementally, except that it recompiles all sources when the Scala compiler that
compiles them changed. `gen-magic-compiler` translates and compiles in any case, since
it runs `magic-compiler/clean` first.

The translation still produces some warnings, mostly where it catches `Throwable` to
express a Scala catch case that Magic's `except` cannot. `-Werror` is therefore off for
this project.

## Bootstrapping

`bootstrap-magic-compiler` runs `gen-magic-compiler` and then compiles the same sources
again with the compiler that the first stage produced: the project
`magic-compiler-bootstrapped`, with output in `magic-compiler/target/magic-compiler-bootstrapped`.
If both stages succeed, the Magic compiler can compile itself.

The second stage runs through `magic-sbt-bridge`, the sbt compiler bridge compiled
against the Magic compiler. The regular bridge cannot drive it, since the binary names
of some classes differ between the Scala and the Magic compiler.

The second stage is not cleaned automatically, so it recompiles only sources whose text
changed. To check that the second stage compiles everything again, for instance after a
change to the translator that affects many sources, run `magic-compiler-bootstrapped/clean`
before `bootstrap-magic-compiler`.

## Testing Magic

`testCompilation magic` runs the Magic test suites in `tests/pos-magic`,
`tests/neg-magic` and `tests/run-magic`.

`scala3-compiler-nonbootstrapped/testOnly dotty.tools.dotc.printing.MagicPrinterTest`
tests the translator: each Scala source in `tests/scala-to-magic` must translate to the
Magic source of the same name next to it. If a translation differs, it is written to a
`.mc.out` file there for comparison.

## Testing the Magic compiler

`magic-compiler-bootstrapped/testCompilation` runs the compilation tests of the compiler,
such as `tests/pos`, `tests/neg` and `tests/run`, with the bootstrapped Magic compiler
instead of the Scala compiler. As with `testCompilation`, a filter selects the tests to
run, as in `magic-compiler-bootstrapped/testCompilation i12682`.
`magic-compiler-bootstrapped/test` runs all tests of the compiler, except the Vulpix
meta-tests.

The test code itself is the translation in `magic-compiler/test`, compiled by the Magic
compiler, so running the tests also checks that the Magic compiler compiles them. The
tests of category `BootstrappedOnlyTests` are left out. They are mostly about macros,
which Magic does not support.

These commands translate the compiler and its tests again if their Scala sources changed,
and they compile both stages as needed, so no other command needs to run first.

## Syntax highlighting in VS Code

The VS Code extension in `vscode-magic` highlights Magic sources, the files ending in
`.mc` or `.magic`. To install it from its sources, build it and link it into the
extensions folder of VS Code:

```
cd vscode-magic
npm install
npm run compile
ln -s "$PWD" ~/.vscode/extensions/magic-lang
```

Then restart VS Code, or run "Developer: Reload Window". Since the link points to the
sources, a reload also picks up later changes to the grammar in
`vscode-magic/syntaxes/magic.tmLanguage.json`.

Alternatively, install the packaged extension with
`code --install-extension vscode-magic/magic-lang-0.0.3.vsix`, or with "Install from
VSIX..." in the `...` menu of the Extensions view. The package may lag behind the
sources, though. To package the current sources, run `npx @vscode/vsce package` in
`vscode-magic`.

`vscode-magic/README.md` describes what is highlighted and how to work on the extension.

## Where things are

- `compiler/src/dotty/tools/dotc/printing/MagicPrinter.scala` prints Scala trees as Magic,
  and `MagicPrinterComments.scala` places the comments.
- `compiler/test/dotty/tools/dotc/printing/ScalaToMagicConversion.scala` drives the
  translations, and `ScalaSourceSplitter.scala` splits sources and redirects references.
- `compiler/src/dotty/tools/dotc/magic/` contains the Magic parser, scanner and typer, and
  `syntax.md` the Magic grammar.
- The sbt projects and commands are defined in `project/Build.scala`.
- `vscode-magic/` contains the VS Code extension for Magic.
