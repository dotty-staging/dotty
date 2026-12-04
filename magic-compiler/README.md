# The Magic compiler

This directory holds the Scala 3 compiler translated to Magic. The sources in
`src/` are generated: they are the Magic translations of the Scala sources in
`compiler/src/dotty`, and every translation run deletes and rewrites them. Fix the
translator or the Scala sources instead of editing them.

All commands below are sbt commands. They work from any sbt project, since they name
their projects explicitly. With `sbt --client`, run them as, for example,
`sbt --client bootstrap-magic-compiler`.

## Translating Scala to Magic

`tomagic-compiler` translates the compiler sources in `compiler/src/dotty` to
`magic-compiler/src/dotty`. The translation of a source goes to the directory of its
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

`gen-magic-compiler` runs `tomagic-compiler` and then compiles the translation from
scratch, which is the project `magic-compiler`. Its sources are the Magic translations
together with the parts of the compiler that are not translated: the Java sources, the
sources in `compiler/src/scala`, and the scalajs-ir sources. They are compiled by the
non-bootstrapped Scala compiler, the same one that compiles the bootstrapped Scala 3
compiler. The output goes to `magic-compiler/target/magic-compiler`.

`magic-compiler/compile` compiles the current translation without translating again.
It compiles incrementally, so after a change to the Scala compiler that compiles it,
run `magic-compiler/clean` first. `gen-magic-compiler` does this itself.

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

## Where things are

- `compiler/src/dotty/tools/dotc/printing/MagicPrinter.scala` prints Scala trees as Magic,
  and `MagicPrinterComments.scala` places the comments.
- `compiler/test/dotty/tools/dotc/printing/ScalaToMagicConversion.scala` drives the
  translations, and `ScalaSourceSplitter.scala` splits sources and redirects references.
- `compiler/src/dotty/tools/dotc/magic/` contains the Magic parser, scanner and typer, and
  `syntax.md` the Magic grammar.
- The sbt projects and commands are defined in `project/Build.scala`.
