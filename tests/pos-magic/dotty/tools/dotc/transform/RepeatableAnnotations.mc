# package dotty.tools.dotc
# package transform
from core import *
from ast.tpd import *
from Contexts import *
from MegaPhase import *
from Annotations import *
from Symbols import defn
from Constants import *
from Types import *
from Decorators import *
from Flags import *
from scala.collection import mutable

class RepeatableAnnotations extends MiniPhase:
    override def phaseName: String = RepeatableAnnotations.name
    override def description: String = RepeatableAnnotations.description
    override def transformTypeDef(tree: TypeDef)(using Context): Tree = transformDef(tree)
    override def transformValDef(tree: ValDef)(using Context): Tree = transformDef(tree)
    override def transformDefDef(tree: DefDef)(using Context): Tree = transformDef(tree)

    private def transformDef(tree: DefTree)(using Context) =
        val annotations = tree.symbol.annotations
        if (not annotations.isEmpty):
            tree.symbol.annotations := aggregateAnnotations(tree.symbol.annotations)
        tree

    private def aggregateAnnotations(annotations: Seq[Annotation])(using Context): List[Annotation] =
        val annsByType = stableGroupBy(annotations, _.symbol)
        annsByType.flatMap:
            case (_, a :: Nil): a :: Nil
            case (sym, anns) if sym.`is`(JavaDefined):
                match sym.getAnnotation(defn.JavaRepeatableAnnot).flatMap(_.argumentConstant(0)):
                case Some(Constant(containerTpe: Type)):
                    val clashingAnns = annsByType.getOrElse(containerTpe.classSymbol, Nil)
                    if clashingAnns.nonEmpty:
                        # this is the same error javac would raise in this case
                        val pos = clashingAnns.head.tree.srcPos
                        report.error("Container must not be present at the same time as the element it contains", pos)
                        Nil
                    else:
                        val aggregated = JavaSeqLiteral(anns.map(_.tree).toList, TypeTree(sym.typeRef))
                        Annotation(containerTpe, NamedArg("value".toTermName, aggregated), sym.span) :: Nil
                case _:
                    val pos = anns.head.tree.srcPos
                    report.error("Not repeatable annotation repeated", pos)
                    Nil
            case (_, anns): anns
        .toList

    private def stableGroupBy[A, K](ins: Seq[A], f: A => K): scala.collection.MapView[K, List[A]] =
        val out = new mutable.LinkedHashMap[K, mutable.ListBuffer[A]]
        for `in` in ins:
            val buffer = out.getOrElseUpdate(f(`in`), new mutable.ListBuffer)
            buffer += `in`
        out.view.mapValues(_.toList)

object RepeatableAnnotations:
    val name: String = "repeatableAnnotations"
    val description: String = "aggregate repeatable annotations"
