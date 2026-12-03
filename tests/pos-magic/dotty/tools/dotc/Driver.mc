# package dotty.tools.dotc
from .dotty.tools import FatalError
from .config import CompilerCommand
from .core.Comments import ContextDoc, ContextDocstrings
from .core.Contexts import *
from .core import MacroClassLoader, RecursionOverflow
from .core.TypeErrors import TypeError
from .dotty.tools.dotc.ast import Positioned
from .dotty.tools.io import AbstractFile, FileExtension
from .reporting import *
from .core.Decorators import *
from .util.chaining import *
from .fromtasty import TASTYCompiler, TastyFileUtil
from scala.annotation import nowarn

open class Driver:
    """ Run the Dotty compiler.

        Extending this class lets you customize many aspect of the compilation
        process, but in most cases you only need to call [[process]] on the
        existing object [[Main]].
    """
    #[protected]# open def newCompiler(using Context): Compiler =
        if (ctx.settings.fromTasty.value): new TASTYCompiler else: new Compiler

    #[protected]# open def emptyReporter: Reporter = new StoreReporter(None)

    @nowarn("msg=Catching StackOverflowError can lead to unexpected behavior") #[protected]# open def doCompile(compiler: Compiler, files: List[AbstractFile])(using Context): Reporter =  # yes, but we immediately exit
        if files.nonEmpty:
            var runOrNull := ctx.run
            try:
                run = compiler.newRun
                runOrNull := run
                run.compile(files)
                finish(compiler, run)
            except Throwable as _ex_ :
                match _ex_ :
                case (ro: RecursionOverflow):
                    report.error(ro.toMessage, ro.pos)(using ro.ctx)
                    ro.ctx.reporter.flush()
                case (so: StackOverflowError):
                    # This should be the ONLY point in the compiler where we catch stack overflows.
                    # The JVM cannot be assumed to function 100% properly after a stack overflow is caught.
                    # This is a pure best-effort attempt at helping the user.
                    report.error:
                        "Stack overflow in the compiler.\n" + "See https://docs.scala-lang.org/overviews/compiler-options/compiling-deeply-nested-code.html\n" + s"Stack trace:\n{so.getStackTrace.mkString("\n  ")}"
                case (ex: FatalError): report.error(ex.getMessage)  # signals that we should fail compilation.
                case (ex: Exception) if ctx.usedBestEffortTasty:
                    report.bestEffortError(ex, "Some best-effort tasty files were not able to be read.")
                    raise ex
                case (ex: TypeError) if not runOrNull.enrichedErrorMessage:
                    println:
                        runOrNull.enrichErrorMessage(s"{ex.toMessage} while compiling {files.map(_.path).mkString(", ")}")
                    raise ex
                case (ex: Exception) if not runOrNull.enrichedErrorMessage:
                    println:
                        runOrNull.enrichErrorMessage(s"Exception while compiling {files.map(_.path).mkString(", ")}")
                    raise ex
                case _: raise
        ctx.reporter

    #[protected]# open def finish(compiler: Compiler, run: Run)(using Context): Unit =
        run.printSummary()
        if not ctx.reporter.errorsReported and run.suspendedUnits.nonEmpty:
            suspendedUnits = run.suspendedUnits.toList
            if (ctx.settings.XprintSuspension.value):
                suspendedHints = run.suspendedHints.toList
                report.echo(i"compiling suspended {suspendedUnits}%, %")
                for (unit, (hint, atInlining)) in suspendedHints:
                    report.echo(s"  {unit} at {if atInlining: "inlining" else: "typer"}: {hint}")
            run1 = compiler.newRun
            run1.compileSuspendedUnits(suspendedUnits, not run.suspendedAtTyperPhase)
            finish(compiler, run1)(using MacroClassLoader.init(ctx.fresh))

    #[protected]# open def initCtx: Context = (new ContextBase).initialCtx
    #[protected]# open def sourcesRequired: Boolean = True
    #[protected]# open def command: CompilerCommand = ScalacCommand

    open def setup(args: Array[String], rootCtx: Context): Option[(List[AbstractFile], Context)] =
        """ Setup context with initialized settings from CLI arguments, then check if there are any settings that
            would change the default behaviour of the compiler.

            @return If there is no setting like `-help` preventing us from continuing compilation,
            this method returns a list of files to compile and an updated Context.
            If compilation should be interrupted, this method returns None.
        """
        ictx = rootCtx.fresh
        summary = command.distill(args, ictx.settings)(ictx.settingsState)
        ictx.setSettings(summary.sstate)
        inContext(ictx):
            if not ctx.settings.XdropComments.value or ctx.settings.XreadComments.value:
                ictx.setProperty(ContextDoc, new ContextDocstrings)

            fileNamesOrNone =
                command.checkUsage(summary, sourcesRequired)(using ctx.settings)(using ctx.settingsState)

            fileNamesOrNone.map: fileNames =>
                MacroClassLoader.init(ictx)
                Positioned.init
                if not ctx.settings.Yreporter.isDefault and ctx.settings.Yreporter.value != "help":
                    try:
                        match Class.forName(ctx.settings.Yreporter.value).getDeclaredConstructor().newInstance():
                        case (userReporter: Reporter): ictx.setReporter(userReporter)
                        case badReporter: report.error(em"Not a reporter: {ctx.settings.Yreporter.value}")
                    except ReflectiveOperationException as e:
                        report.error(em"Could not create reporter {ctx.settings.Yreporter.value}: {e}")
                files = fileNames.flatMap(ctx.getFile)
                (files, fromTastySetup(files))

    #[protected]# open def fromTastySetup(files: List[AbstractFile])(using Context): Context =
        """ Setup extra classpath of tasty and jar files"""
        if ctx.settings.fromTasty.value:
            val newEntries: List[String] =
                files.flatMap: file =>
                    if not file.exists:
                        report.error(em"File does not exist: {file.path}")
                        `None`
                    else:
                        match file.ext:
                        case FileExtension.Jar: Some(file.path)
                        case FileExtension.Tasty | FileExtension.Betasty:
                            match TastyFileUtil.getClassPath(file, ctx.withBestEffortTasty):
                            case Some(classpath): Some(classpath)
                            case _:
                                report.error(em"Could not load classname from: {file.path}")
                                `None`
                        case _:
                            report.error(em"File extension used with -from-tasty is not `tasty` or `jar`: {file.path}")
                            `None`
                .distinct

            ctx1 = ctx.fresh
            fullClassPath = (newEntries :+ ctx.settings.classpath.value).mkString(java.io.File.pathSeparator)
            ctx1.setSetting(ctx1.settings.classpath, fullClassPath)
        else: ctx

    def process(args: Array[String], simple: interfaces.SimpleReporter | Null, callback: interfaces.CompilerCallback | Null): interfaces.ReporterResult =
        """ Entry point to the compiler that can be conveniently used with Java reflection.

            This entry point can easily be used without depending on the `dotty` package,
            you only need to depend on `dotty-interfaces` and call this method using
            reflection. This allows you to write code that will work against multiple
            versions of dotty without recompilation.

            The trade-off is that you can only pass a SimpleReporter to this method
            and not a normal Reporter which is more powerful.

            Usage example: [[https://github.com/scala/scala3/tree/master/compiler/test/dotty/tools/dotc/InterfaceEntryPointTest.scala]]

            @param args       Arguments to pass to the compiler.
            @param simple     Used to log errors, warnings, and info messages.
                              The default reporter is used if this is `null`.
            @param callback   Used to execute custom code during the compilation
                              process. No callbacks will be executed if this is `null`.
            @return
        """
        reporter = if (simple == None): None else: Reporter.fromSimpleReporter(simple)
        process(args, reporter, callback)

    def process(args: Array[String], reporter: Reporter | Null = None, callback: interfaces.CompilerCallback | Null = None): Reporter =
        """ Principal entry point to the compiler.

            Usage example: [[https://github.com/scala/scala3/tree/master/compiler/test/dotty/tools/dotc/EntryPointsTest.scala.disabled]]
            in method `runCompiler`

            @param args       Arguments to pass to the compiler.
            @param reporter   Used to log errors, warnings, and info messages.
                              The default reporter is used if this is `null`.
            @param callback   Used to execute custom code during the compilation
                              process. No callbacks will be executed if this is `null`.
            @return           The `Reporter` used. Use `Reporter#hasErrors` to check
                              if compilation succeeded.
        """
        compileCtx = initCtx.fresh
        if (reporter != None): compileCtx.setReporter(reporter)
        if (callback != None): compileCtx.setCompilerCallback(callback)
        process(args, compileCtx)

    open def process(args: Array[String]): Reporter =
        """ Entry point to the compiler with no optional arguments.

            This overload is provided for compatibility reasons: the
            `RawCompiler` of sbt expects this method to exist and calls
            it using reflection. Keeping it means that we can change
            the other overloads without worrying about breaking compatibility
            with sbt.
        """
        process(args, None: Reporter | Null, None: interfaces.CompilerCallback | Null)

    open def process(args: Array[String], rootCtx: Context): Reporter =
        """ Entry point to the compiler using a custom `Context`.

            In most cases, you do not need a custom `Context` and should
            instead use one of the other overloads of `process`. However,
            the other overloads cannot be overridden, instead you
            should override this one which they call internally.

            Usage example: [[https://github.com/scala/scala3/tree/master/compiler/test/dotty/tools/dotc/EntryPointsTest.scala.disabled]]
            in method `runCompilerWithContext`

            @param args       Arguments to pass to the compiler.
            @param rootCtx    The root Context to use.
            @return           The `Reporter` used. Use `Reporter#hasErrors` to check
                              if compilation succeeded.
        """
        match setup(args, rootCtx):
        case Some((files, compileCtx)): doCompile(newCompiler(using compileCtx), files)(using compileCtx)
        case `None`: rootCtx.reporter

    open def main(args: Array[String]): Unit = sys.exit(if (process(args).hasErrors): 1 else: 0)
