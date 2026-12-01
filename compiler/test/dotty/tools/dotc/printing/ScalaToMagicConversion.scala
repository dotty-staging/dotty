package dotty.tools
package dotc
package printing

import org.junit.Test
import org.junit.Assume.assumeTrue

import java.nio.file.{Files, Path, Paths}
import scala.io.Codec
import scala.jdk.CollectionConverters.*
import core.Contexts.*
import core.Comments.Comment
import util.SourceFile
import reporting.{Diagnostic, StoreReporter}
import io.{Directory, PlainDirectory, PlainFile}

/** Translations of large sets of Scala sources to Magic, which report the sources
 *  that are not translated completely or whose translations do not parse as Magic.
 *  These are not regular tests: they run only if the system property `dotty.tomagic`
 *  selects them, which is what the sbt commands `tomagic-tests` and `tomagic-compiler` do.
 *
 *  For every source, the report has a line for each of the following:
 *   - `CRASH`: the translation threw an exception
 *   - `UNTRANSLATABLE`: the translation has untranslatable parts in `{{<...>}}`
 *   - `FAIL`: the translation does not parse as Magic
 *   - `LOST`, `DUP`: a comment of the source seems to be missing in the translation,
 *     or to appear more often. These lines are printed only if the system property
 *     `dotty.tomagic.verbose` is set, as in `sbt "tomagic-tests -Ddotty.tomagic.verbose=true"`.
 *     The check is a heuristic with false positives, for instance for comments that
 *     repeat code that is translated.
 *  The report ends with a summary of the counts.
 */
class ScalaToMagicConversion extends DottyTest:

  private def selected(name: String): Boolean = System.getProperty("dotty.tomagic") == name

  private val verbose = System.getProperty("dotty.tomagic.verbose") != null

  /** Translate the files in `tests/pos` and `tests/run`, writing the translation of
   *  a file `tests/pos/f.scala` to `out/magic/tests/pos/f.mc`
   */
  @Test def tests: Unit =
    assumeTrue(selected("tests"))
    val paths =
      for
        dir <- List("tests/pos", "tests/run")
        file <- Directory(dir).files.filter(_.name.endsWith(".scala")).toList.sortBy(_.name)
      yield file.jpath
    val outRoot = Paths.get("out/magic")
    convert(paths, path => outRoot.resolve(path.toString.stripSuffix(".scala") + ".mc"))
    println(s"translations written to $outRoot")

  /** Translate the sources of the compiler in `compiler/src/dotty`, writing the
   *  translations to `tests/pos-magic/dotty`
   */
  @Test def compiler: Unit =
    assumeTrue(selected("compiler"))
    val srcRoot = Paths.get("compiler/src/dotty")
    val outRoot = Paths.get("tests/pos-magic/dotty")
    val paths = Files.walk(srcRoot).iterator.asScala
      .filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString)
    ctx = ctx.fresh.setSetting(ctx.settings.language, Nil) // the compiler uses no language imports
    convert(paths, path => outRoot.resolve(srcRoot.relativize(path).toString.stripSuffix(".scala") + ".mc"))
    addPackageFiles(outRoot)
    println(s"translations written to $outRoot")

  /** Make `root` and all directories below it Magic packages, by adding a `package.mc`
   *  file to each directory that has none, which is any directory whose Scala sources
   *  have no `package.scala`. Magic derives the package of a source from the directories
   *  that have a `package.mc` file, up to the outermost one, the root of the project,
   *  whose name is not part of the package. So the parent of `root` gets a `package.mc`
   *  file as well, which makes the package of `root/a/b/C.mc` be `root.a.b`.
   */
  private def addPackageFiles(root: Path): Unit =
    val dirs = Files.walk(root).iterator.asScala.filter(Files.isDirectory(_)).toList
    for dir <- root.toAbsolutePath.getParent :: dirs do
      val file = dir.resolve("package.mc")
      if !Files.exists(file) then
        Files.writeString(file, "# Marks this directory as a Magic package\n")

  /** The outcome of translating a source */
  private enum Result:
    case Translated(text: String, comments: List[Comment])
    case Skipped(msg: String)
    case Crashed(ex: Throwable)

  private def translate(path: Path): Result =
    val source = SourceFile(PlainFile(io.File(path)), PlainDirectory(Directory(".")), Codec.UTF8)
    val reporter = StoreReporter(null)
    val parseCtx = ctx.fresh.setReporter(reporter).setCompilationUnit(CompilationUnit(source))
    inContext(parseCtx):
      try
        val parser = parsing.Parsers.Parser(source)
        val tree = parser.parse()
        if reporter.hasErrors then
          Result.Skipped(reporter.removeBufferedMessages.head.message.linesIterator.next())
        else
          val scalaPrinter = RefinedPrinter(ctx.fresh.setSetting(ctx.settings.color, "never"))
          val text = MagicPrinter(scalaPrinter, fromScala = true, parser.in.comments).toText(tree).mkString()
          Result.Translated(text, parser.in.comments)
      catch case ex: (Exception | StackOverflowError) => Result.Crashed(ex)

  /** The errors when parsing `text` as Magic */
  private def magicErrors(name: String, text: String): List[Diagnostic] =
    val reporter = StoreReporter(null)
    val source = SourceFile.virtual(name, text)
    val parseCtx = ctx.fresh.setReporter(reporter).setCompilationUnit(CompilationUnit(source))
    try magic.Parsers.Parser(source)(using parseCtx).parse()
    catch case ex: AssertionError => println(s"PARSECRASH: $name: $ex")
    reporter.removeBufferedMessages.filter(_.isInstanceOf[Diagnostic.Error])

  /** Report the comments of `sourceText` that are missing in `text` or appear more often */
  private def checkComments(path: Path, text: String, comments: List[Comment]): Unit =
    val sourceText = Files.readString(path)
    def count(s: String, part: String) = s.sliding(part.length).count(_ == part)
    for
      c <- comments if !c.raw.startsWith("/**") // docstrings are reformatted
      part <- c.raw.stripPrefix("//").stripPrefix("/*").stripSuffix("*/")
        .linesIterator.map(_.trim).find(_.length >= 8)
    do
      val (inSource, inText) = (count(sourceText, part), count(text, part))
      if inText < inSource then println(s"LOST: $path: $part")
      else if inText > inSource then println(s"DUP: $path: $part")

  /** Translate the sources at `paths`, writing each translation to the path given by
   *  `out`, and report the results.
   */
  private def convert(paths: List[Path], out: Path => Path): Unit =
    var clean, untranslatable, failed, skipped, crashed = 0
    for path <- paths do
      translate(path) match
        case Result.Skipped(msg) =>
          skipped += 1
          println(s"SKIP: $path: $msg")
        case Result.Crashed(ex) =>
          crashed += 1
          println(s"CRASH: $path: $ex")
        case Result.Translated(text, comments) =>
          val name = path.getFileName.toString.stripSuffix(".scala") + ".mc"
          val outPath = out(path)
          Files.createDirectories(outPath.getParent)
          // `getBytes` replaces unpaired surrogates, which some tests contain, by `?`
          Files.write(outPath, (text + "\n").getBytes(java.nio.charset.StandardCharsets.UTF_8))
          if verbose then checkComments(path, text, comments)
          if text.contains("{{<") then
            untranslatable += 1
            println(s"UNTRANSLATABLE: $path: ${text.linesIterator.count(_.contains("{{<"))} lines")
          else
            val errors = magicErrors(name, text + "\n")
            if errors.isEmpty then clean += 1
            else
              failed += 1
              val line = errors.head.pos.line
              println(s"FAIL: $path: ${errors.head.message.linesIterator.next()} at line ${line + 1}")
              println(s"    | ${text.linesIterator.drop(line).nextOption().getOrElse("")}")
    println(s"files ${paths.length}, clean $clean, untranslatable $untranslatable, "
      + s"reparse failures $failed, skipped $skipped, crashes $crashed")
end ScalaToMagicConversion
