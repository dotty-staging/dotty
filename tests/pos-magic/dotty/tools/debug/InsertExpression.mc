# package dotty.tools.debug
from dotty.tools.dotc.ast.untpd import *
from dotty.tools.dotc.core.Constants import Constant
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Names import *
from dotty.tools.dotc.core.Phases import Phase
from dotty.tools.dotc.parsing import Parsers
from dotty.tools.dotc import report
from dotty.tools.dotc.util import NoSourcePosition
from dotty.tools.dotc.util import SourceFile
from dotty.tools.dotc.util import SourcePosition
from dotty.tools.dotc.util.Spans import Span
from dotty.tools.dotc.util import SrcPos
from dotty.tools.io import VirtualFile
from java.nio.charset import StandardCharsets

private class InsertExpression(config: ExpressionCompilerConfig) extends Phase:
    """This phase inserts the expression being evaluated at the line of the breakpoint
       and inserts the expression class in the same package (so that it can access package private symbols).

       Before:
         package example:
           class A:
             def m: T =
               body // breakpoint here

       After:
         package example:
           class A:
             def m: T =
               val expression =
                 println("") // effect, to prevent constant-folding
                 expr        // inserted expression
               body          // breakpoint here

           class Expression(thisObject: Any, names: Array[String], values: Array[Any]):
             def evaluate(): Any = ()
    """
    private var expressionInserted := False
    override def phaseName: String = InsertExpression.name
    override def isCheckable: Boolean = False
    private val (indexCheck, returnTypeCheck) =
        if config.oldSyntax:
            ("if (idx == -1) throw new NoSuchElementException(name)", "if (returnTypeName == \"void\") { () } else { res }")
        else:
            ("if idx == -1 then throw new NoSuchElementException(name)", "if returnTypeName == \"void\" then () else res")

    # TODO move reflection methods (callMethod, getField, etc) to scala3-library
    # under scala.runtime (or scala.debug?) to avoid recompiling them again and again
    private val expressionClassSource =
        s"|class {config.expressionClassName}(thisObject: Any, names: Array[String], values: Array[Any]) {{\n        |  import java.lang.reflect.InvocationTargetException\n        |  val classLoader = getClass.getClassLoader\n        |\n        |  def evaluate(): Any =\n        |    ()\n        |\n        |  def getThisObject(): Any = thisObject\n        |\n        |  def getLocalValue(name: String): Any = {{\n        |    val idx = names.indexOf(name)\n        |    {indexCheck}\n        |    else values(idx)\n        |  }}\n        |\n        |  def setLocalValue(name: String, value: Any): Any = {{\n        |    val idx = names.indexOf(name)\n        |    {indexCheck}\n        |    else values(idx) = value\n        |  }}\n        |\n        |  def callMethod(obj: Any, className: String, methodName: String, paramTypesNames: Array[String], returnTypeName: String, args: Array[Object]): Any = {{\n        |    val clazz = classLoader.loadClass(className)\n        |    val method = clazz.getDeclaredMethods\n        |      .find {{ m =>\n        |        m.getName == methodName &&\n        |          m.getReturnType.getName == returnTypeName &&\n        |          m.getParameterTypes.map(_.getName).toSeq == paramTypesNames.toSeq\n        |      }}\n        |      .getOrElse(throw new NoSuchMethodException(methodName))\n        |    method.setAccessible(true)\n        |    val res = unwrapException(method.invoke(obj, args*))\n        |    {returnTypeCheck}\n        |  }}\n        |\n        |  def callConstructor(className: String, paramTypesNames: Array[String], args: Array[Object]): Any = {{\n        |    val clazz = classLoader.loadClass(className)\n        |    val constructor = clazz.getConstructors\n        |      .find {{ c => c.getParameterTypes.map(_.getName).toSeq == paramTypesNames.toSeq }}\n        |      .getOrElse(throw new NoSuchMethodException(s\"new $className\"))\n        |    constructor.setAccessible(true)\n        |    unwrapException(constructor.newInstance(args*))\n        |  }}\n        |\n        |  def getField(obj: Any, className: String, fieldName: String): Any = {{\n        |    val clazz = classLoader.loadClass(className)\n        |    val field = clazz.getDeclaredField(fieldName)\n        |    field.setAccessible(true)\n        |    field.get(obj)\n        |  }}\n        |\n        |  def setField(obj: Any, className: String, fieldName: String, value: Any): Any = {{\n        |    val clazz = classLoader.loadClass(className)\n        |    val field = clazz.getDeclaredField(fieldName)\n        |    field.setAccessible(true)\n        |    field.set(obj, value)\n        |  }}\n        |\n        |  def getOuter(obj: Any, outerTypeName: String): Any = {{\n        |    val clazz = obj.getClass\n        |    val field = getSuperclassIterator(clazz)\n        |      .flatMap(_.getDeclaredFields.toSeq)\n        |      .find {{ field => field.getName == \"$outer\" && field.getType.getName == outerTypeName }}\n        |      .getOrElse(throw new NoSuchFieldException(\"$outer\"))\n        |    field.setAccessible(true)\n        |    field.get(obj)\n        |  }}\n        |\n        |  def getStaticObject(className: String): Any = {{\n        |    val clazz = classLoader.loadClass(className)\n        |    val field = clazz.getDeclaredField(\"MODULE$\")\n        |    field.setAccessible(true)\n        |    field.get(null)\n        |  }}\n        |\n        |  def getSuperclassIterator(clazz: Class[?]): Iterator[Class[?]] =\n        |    Iterator.iterate(clazz: Class[?] | Null)(_.nn.getSuperclass)\n        |      .takeWhile(_ != null)\n        |      .map(_.nn)\n        |\n        |  // A fake method that is used as a placeholder in the extract-expression phase.\n        |  // The resolve-reflect-eval phase resolves it to a call of one of the other methods in this class.\n        |  def reflectEval(qualifier: Object, term: String, args: Array[Object]): Any = ???\n        |\n        |  private def unwrapException(f: => Any): Any =\n        |    try f catch {{\n        |      case e: InvocationTargetException => throw e.getCause\n        |    }}\n        |}}\n        |".stripMargin

    #[protected]# def run(using Context): Unit =
        val inserter = Inserter(parseExpression, parseExpressionClass)
        ctx.compilationUnit.untpdTree := inserter.transform(ctx.compilationUnit.untpdTree)

    private class Inserter(expression: Tree, expressionClass: Seq[Tree]) extends UntypedTreeMap:
        override def transform(tree: Tree)(using Context): Tree =
            match tree:
            case (tree: PackageDef):
                val transformed = super.transform(tree).asInstanceOf[PackageDef]
                if expressionInserted:
                    # set to `false` to prevent inserting `Expression` class in other `PackageDef`s
                    expressionInserted := False
                    cpy.PackageDef(transformed)(
                        transformed.pid,
                        transformed.stats ++ expressionClass.map(_.withSpan(tree.span))
                    )
                else: transformed
            case DefDef(name, paramss, tpt, rhs) as tree if rhs != EmptyTree and isOnBreakpoint(tree):
                cpy.DefDef(tree)(name, paramss, tpt, mkExprBlock(expression, tree.rhs))
            case Match(selector, caseDefs) as tree if isOnBreakpoint(tree) or caseDefs.exists(isOnBreakpoint):
                # the expression is on the match or a case of the match
                # if it is on the case of the match the program could pause on the pattern, the guard or the body
                # we assume it pauses on the pattern because that is the first instruction
                # in that case we cannot compile the expression val in the pattern, but we can compile it in the selector
                cpy.Match(tree)(mkExprBlock(expression, selector), caseDefs)
            case ValDef(name, tpt, _) as tree if isOnBreakpoint(tree):
                cpy.ValDef(tree)(name, tpt, mkExprBlock(expression, tree.rhs))
            case PatDef(mods, pat, tpt, rhs) as tree if isOnBreakpoint(tree):
                PatDef(mods, pat, tpt, mkExprBlock(expression, rhs))
            case (tree: (Ident | Select | GenericApply | Literal | This | New | InterpolatedString | OpTree | Tuple | Assign | Block)) if isOnBreakpoint(tree):
                mkExprBlock(expression, tree)
            # for loop: we insert the expression on the first enumeration
            case ForYield(enums, rhs) as tree if isOnBreakpoint(tree):
                ForYield(transform(enums.head) :: enums.tail, rhs)
            case ForDo(enums, rhs) as tree if isOnBreakpoint(tree):
                ForDo(transform(enums.head) :: enums.tail, rhs)
            # generator of for loop: we insert the expression on the rhs
            case GenFrom(pat, rhs, checkMode) as tree if isOnBreakpoint(tree):
                GenFrom(pat, mkExprBlock(expression, rhs), checkMode)
            case GenAlias(pat, rhs) as tree if isOnBreakpoint(tree): GenAlias(pat, mkExprBlock(expression, rhs))
            case tree: super.transform(tree)

    private def parseExpression(using Context): Tree =
        val sourceFile = SourceFile.virtual("<expression>", config.expression)
        parse(sourceFile)

    private def parseExpressionClass(using Context): Seq[Tree] =
        val sourceFile = SourceFile.virtual("<expression class>", expressionClassSource)
        val newCtx = ctx.fresh.setSource(sourceFile)
        val parser = Parsers.Parser(sourceFile)(using newCtx)
        parser.parse().asInstanceOf[PackageDef].stats

    private def parse(sourceFile: SourceFile)(using Context): Tree =
        val newCtx = ctx.fresh.setSource(sourceFile)
        val parser = Parsers.Parser(sourceFile)(using newCtx)
        val stats = parser.blockStatSeq(outermost = True)
        if stats.length > 1: Block(stats.take(stats.length - 1), stats.last) else: stats.head

    private def isOnBreakpoint(tree: Tree)(using Context): Boolean =
        val startLine = if tree.span.exists: tree.sourcePos.startLine + 1 else: -1
        startLine == config.breakpointLine

    private def mkExprBlock(expr: Tree, tree: Tree)(using Context): Tree =
        if expressionInserted:
            warnOrError("expression already inserted", tree.srcPos)
            tree
        else:
            expressionInserted := True
            val valDef = ValDef(config.expressionTermName, TypeTree(), expr)

            # we insert a fake effectful tree to avoid the constant-folding of the block during the firstTransform phase
            val effect =
                Apply(
                    Select(Select(Ident(termName("scala")), termName("Predef")), termName("print")),
                    List(Literal(Constant("")))
                )

            Block(List(valDef, effect), tree)

    # only fails in test mode
    private def warnOrError(msg: String, srcPos: SrcPos)(using Context): Unit =
        if config.testMode: report.error(msg, srcPos) else: report.warning(msg, srcPos)

private object InsertExpression:
    val name: String = "insertExpression"
