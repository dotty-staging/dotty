# package dotty.tools.debug
from .dotty.tools.dotc.ast.tpd import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core import SymUtils
import java.util as ju
from .ju.function import Consumer

open class ExpressionCompilerConfig #[private[debug]]# (packageName: String, outputClassName: String, private[debug] open val breakpointLine: Int, private[debug] open val expression: String, private[debug] open val localVariables: ju.Set[String], private[debug] open val errorReporter: Consumer[String], private[debug] open val testMode: Boolean, private[debug] open val oldSyntax: Boolean):
    open def withPackageName(packageName: String): ExpressionCompilerConfig =
        copy(packageName = packageName)

    open def withOutputClassName(outputClassName: String): ExpressionCompilerConfig =
        copy(outputClassName = outputClassName)

    open def withBreakpointLine(breakpointLine: Int): ExpressionCompilerConfig =
        copy(breakpointLine = breakpointLine)

    open def withExpression(expression: String): ExpressionCompilerConfig =
        copy(expression = expression)

    open def withLocalVariables(localVariables: ju.Set[String]): ExpressionCompilerConfig =
        copy(localVariables = localVariables)

    open def withErrorReporter(errorReporter: Consumer[String]): ExpressionCompilerConfig =
        copy(errorReporter = errorReporter)

    private[debug] open val expressionTermName: TermName = termName(outputClassName.toLowerCase)
    private[debug] open val expressionClassName: TypeName = typeName(outputClassName)

    private[debug] open def expressionClass(using Context): ClassSymbol =
        if packageName.isEmpty: requiredClass(outputClassName)
        else: requiredClass(s"{packageName}.{outputClassName}")

    private[debug] open def evaluateMethod(using Context): Symbol =
        expressionClass.info.decl(termName("evaluate")).symbol

    private def copy(packageName: String = packageName, outputClassName: String = outputClassName, breakpointLine: Int = breakpointLine, expression: String = expression, localVariables: ju.Set[String] = localVariables, errorReporter: Consumer[String] = errorReporter) =
        new ExpressionCompilerConfig(
            packageName,
            outputClassName,
            breakpointLine,
            expression,
            localVariables,
            errorReporter,
            testMode,
            oldSyntax
        )

object ExpressionCompilerConfig:
    def apply(): ExpressionCompilerConfig =
        new ExpressionCompilerConfig(
            packageName = "",
            outputClassName = "",
            breakpointLine = -1,
            expression = "",
            localVariables = ju.Collections.emptySet,
            errorReporter = _ => (),
            testMode = False,
            oldSyntax = False
        )
