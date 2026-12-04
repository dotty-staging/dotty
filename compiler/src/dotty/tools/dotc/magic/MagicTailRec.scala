package dotty.tools
package dotc
package magic

import core.*
import Contexts.*, Flags.*, Symbols.*
import ast.tpd.*
import transform.TailRec

/** `TailRec` for programs that may contain Magic code. Magic has no `final`
 *  modifier, but a method of a Magic class that is neither `open` nor abstract
 *  can only be overridden in its own compilation unit. Such a method cannot be
 *  overridden if no class of that unit overrides it.
 */
class MagicTailRec extends TailRec:

  /** The compilation unit whose classes are cached in `unitClasses` */
  private var classesUnit: CompilationUnit | Null = null

  /** The classes defined in `classesUnit` */
  private var unitClasses: List[Symbol] = Nil

  /** The classes defined in the current compilation unit */
  private def classesOfUnit(using Context): List[Symbol] =
    if classesUnit ne ctx.compilationUnit then
      val buf = List.newBuilder[Symbol]
      ctx.compilationUnit.tpdTree.foreachSubTree:
        case tdef: TypeDef if tdef.isClassDef => buf += tdef.symbol
        case _ =>
      unitClasses = buf.result()
      classesUnit = ctx.compilationUnit
    unitClasses

  override protected def isNotOverridden(method: Symbol)(using Context): Boolean =
    super.isNotOverridden(method) || {
      val owner = method.owner
      owner.isClass && owner.is(Magic) && method.isEffectivelySealed
      && !classesOfUnit.exists: cls =>
        (cls ne owner) && cls.derivesFrom(owner) && method.overridingSymbol(cls.asClass).exists
    }
end MagicTailRec
