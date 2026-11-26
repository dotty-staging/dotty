package dotty.tools
package dotc
package magic

import core.*
import ast.*
import Trees.*
import Constants.*
import StdNames.*
import Scopes.*
import Denotations.*
import Contexts.*
import Symbols.*
import Types.*
import SymDenotations.*
import Annotations.*
import Names.*
import NameOps.*
import NameKinds.*
import NamerOps.*
import ContextOps.*
import Flags.*
import typer.*
import ProtoTypes.*
import Decorators.*
import annotation.constructorOnly
import util.Stats.*
import config.Printers.typr
import typer.*
import reporting.*
import ErrorReporting.*
import scala.collection.mutable
import util.SrcPos
import annotation.tailrec
import backend.sjs.JSDefinitions
import util.Property

object MagicTyper:
    /** The closest enclosing caught exception binder */
    private val CaughtExeption: Property.Key[Symbol] = Property.Key()

    private val disabledPredefConversionNames: Set[Name] =
      Set("tuple2ToZippedOps".toTermName, "tuple3ToZippedOps".toTermName)

class MagicTyper(nestingLevel: Int = 0) extends Typer(nestingLevel):
  import MagicTyper.*
  import Typer.*
  import tpd.{cpy as _, *}
  import untpd.cpy

  override def newLikeThis(nestingLevel: Int): Typer = MagicTyper(nestingLevel)

  /** A temporary data item valid for a single `findRef`:
   *  The set of all root import symbols that have been
   *  encountered as a qualifier of an import so far.
   *  Note: It would be more proper to move importedFromRoot into typedIdent.
   *  We should check that this has no performance degradation, however.
   */
  private var unimported: Set[Symbol] = Set.empty

  /** Find the type of an identifier with given `name` in given context `ctx`.
   *   @param name       the name of the identifier
   *   @param required   flags the result's symbol must have
   *   @param excluded   flags the result's symbol must not have
   *   @param pos        indicates position to use for error reporting
   *   @param extMethod  true if `resolve` is called from an expansion of
   *                     an extension method, i.e. when `e.m` is expanded to `m(e)` and
   *                     a reference for `m` is searched.
   *   @param relImport  true if we resolve a relative import. In that case, we also
   *                     consider modules in enclosing packages.
   */
  private def resolve(name: Name, required: FlagSet, excluded: FlagSet, pos: SrcPos,
      extMethod: Boolean = false, relImport: Boolean = false)(using Context): Type =
    import BindingPrec.*
    val refctx = ctx

    def fail(msg: Message) = report.error(msg, pos)

    /** A symbol qualifies if it really exists and is not a package class.
     *  Package classes are part of their parent's scope, because otherwise
     *  we could not reload them via `_.member`. On the other hand, accessing a
     *  package as a type from source is always an error.
     */
    def qualifies(denot: Denotation): Boolean =
      reallyExists(denot) && !denot.symbol.is(PackageClass)

    /** Find the denotation of enclosing `name` in given context `ctx`.
     *  @param previous    A denotation that was found in a more deeply nested scope,
     *                     or else `NoDenotation` if nothing was found yet.
     *  @param prevPrec    The binding precedence of the previous denotation,
     *                     or else `NothingBound` if nothing was found yet.
     *  @param prevCtx     The context of the previous denotation,
     *                     or else `NoContext` if nothing was found yet.
     */
    def resolveRecur(previous: Type, prevPrec: BindingPrec, prevCtx: Context)(using Context): Type =
      //println(i"resolve $name $previous ${ctx.owner}, ${ctx.scope}")

      // Can this scope contain new definitions relative to lastCtx, the context
      /// immediately nested in it? This is usually he first context where either
      // the scope or the owner changes. But for package contexts, it's
      // the opposite: the last context before the package changes. This distinction
      // is made so that top-level imports following a package clause are
      // logically nested in that package clause.
      def isNewDefScopeEnclosing(lastCtx: Context)(using Context) =
        if ctx.owner.is(Package) && !ctx.owner.isRoot
        then ctx.owner ne ctx.outer.owner
        else (ctx.scope ne lastCtx.scope) || (ctx.owner ne lastCtx.owner)

      /** Disambiguate previously found result from an inner context
       *  with new result found in an outer context and call resolveRecur
       *  with winning result and its precedence.
       *  @param found     The newly found result
       *  @param foundPrec   Its precedence
       */
      def foundRef(found: Type, foundPrec: BindingPrec)(using Context): Type =
        //println(i"found: $name, $found, $foundPrec")
        val outer = ctx.outer
        if prevPrec.isExplicit && !foundPrec.isExplicit then
          resolveRecur(previous, prevPrec, prevCtx)(using outer)
        else if prevPrec == NothingBound
            || !isNewDefScopeEnclosing(prevCtx) && foundPrec.isExplicit && !prevPrec.isExplicit
        then
          resolveRecur(found, foundPrec, ctx)(using outer)
        else if TypeComparer.isSameRef(previous, found) then
          resolveRecur(previous, prevPrec, prevCtx)(using outer)
        else if extMethod && foundPrec.isImportPrec && foundPrec == prevPrec then
          resolveRecur(OrType(previous, found, soft = false), foundPrec, ctx)(using outer)
        else
          fail(AmbiguousReference(name, foundPrec, prevPrec, prevCtx,
            isExtension = previous.termSymbol.is(ExtensionMethod) && found.termSymbol.is(ExtensionMethod)))
          resolveRecur(previous, prevPrec, prevCtx)(using outer)

      def selection(imp: ImportInfo, name: Name): Type =
        imp.importSym.info match
          case ImportType(expr) =>
            val pre = expr.tpe
            def findMember(excluded: FlagSet) =
              if ctx.isJava then
                ctx.javaFindMember(name, pre, lookInCompanion = true, required, excluded)
              else
                pre.memberBasedOnFlags(name, required, excluded)
            val denot0 = findMember(excluded)
            var accessibleDenot = denot0.accessibleFrom(pre)(using refctx)
              // Pass refctx so that any errors are reported in the context of the
              // reference instead of the context of the import scope
            if !accessibleDenot.exists && denot0.hasAltWith(_.symbol.is(Private)) then
              // Tricky case where when selecting a member we find a private definition
              // first, which is not accessible, but which shadows another definition.
              // In this case, select by not looking at private members at all.
              accessibleDenot =
                findMember(excluded | Private).accessibleFrom(pre)(using refctx)
            if accessibleDenot.exists then
              def isScalaJsPseudoUnion =
                accessibleDenot.name == tpnme.raw.BAR
                && ctx.settings.scalajs.value
                && accessibleDenot.symbol == JSDefinitions.jsdefn.PseudoUnionClass
              // Just like Scala2Unpickler reinterprets Scala.js pseudo-unions
              // as real union types, we want references to `A | B` in sources
              // to be typed as a real union even if `js.|` has been imported,
              // so we ignore that import.
              if reallyExists(accessibleDenot) && !isScalaJsPseudoUnion then
                if unimported.isEmpty || !unimported.contains(pre.termSymbol) then
                  return pre.select(name, accessibleDenot).makePackageObjPrefixExplicit
          case _ =>
            if imp.importSym.isCompleting then
              report.warning(i"cyclic ${imp.importSym}, ignored", pos)
        NoType

      /** The type representing a named import with enclosing name when imported
       *  from given `site` and `selectors`.
       */
      def namedImportRef(imp: ImportInfo)(using Context): Type = {
        val termName = name.toTermName
        def recur(selectors: List[untpd.ImportSelector]): Type = selectors match
          case selector :: rest =>
            def checkUnambiguous(found: Type) =
              val other = recur(selectors.tail)
              if other.exists && found.exists && found != other then
                fail(em"reference to `$name` is ambiguous; it is imported twice")
              found

            if selector.rename == termName && !selector.isUnimport then
              val memberName =
                if selector.name == termName then name
                else if name.isTypeName then selector.name.toTypeName
                else selector.name
              checkUnambiguous(selection(imp, memberName))
            else
              recur(rest)

          case nil =>
            NoType

        recur(imp.selectors)
      }

      /** The type representing a wildcard import with enclosing name when imported
       *  from given import info
       */
      def wildImportRef(imp: ImportInfo)(using Context): Type =
        if !imp.importSym.isCompleting
            && imp.isWildcardImport
            && !imp.excluded.contains(name.toTermName)
            && name != nme.CONSTRUCTOR
        then selection(imp, name)
        else NoType

      /** Is `denot` the denotation of a self symbol? */
      def isSelfDenot(denot: Denotation)(using Context) = denot match {
        case denot: SymDenotation => denot.is(SelfName)
        case _ => false
      }

      // Does reference `tp` refer only to inherited symbols?
      def isInherited(denot: Denotation, curOwner: Symbol) =
        def isCurrent(mbr: SingleDenotation): Boolean =
          !mbr.symbol.exists || mbr.symbol.owner == curOwner
        curOwner.isClass && denot.match
          case denot: SingleDenotation => !isCurrent(denot)
          case denot => !denot.hasAltWith(isCurrent)

      def foundDenot(defDenot: Denotation, curOwner: Symbol) =
        val found =
          if isSelfDenot(defDenot) then
            if defDenot.symbol.maybeOwner.exists
            then curOwner.enclosingClass.thisType
            else defDenot.info.asInstanceOf[RecThis]
          else
            val effectiveOwner =
              if curOwner.isTerm && defDenot.symbol.maybeOwner.isType then
                // Don't mix NoPrefix and thisType prefixes, since type comparer
                // would not detect types to be compatible.
                defDenot.symbol.owner
              else
                curOwner
            effectiveOwner.thisType.select(name, defDenot)
        val foundPrec = found match
          case found: NamedType if isInherited(found.denot, curOwner) => Inheritance
          case _ => Definition
        foundRef(found, foundPrec)

      @tailrec def loop(lastCtx: Context)(using Context): Type =
        val curOwner = ctx.owner
        val outer = ctx.outer
        if ctx.scope eq EmptyScope then
          return previous
        if isNewDefScopeEnclosing(lastCtx) then
          if prevPrec == Definition
              || prevPrec == NamedImport && (!extMethod || curOwner.is(Package))
          then
            return previous
          else
            val defDenot = ctx.denotNamed(name, required, excluded)
            if qualifies(defDenot) then
              return foundDenot(defDenot, curOwner)

        val curImport = ctx.importInfo
        if curImport != null && (curImport ne outer.importInfo) then
          val namedImp = namedImportRef(curImport)
          if namedImp.exists then
            foundRef(namedImp, NamedImport)
          else
            val wildImp = wildImportRef(curImport)
            if wildImp.exists then
              if curImport.isRootImport
              then wildImp // for root imports, first result always wins
              else foundRef(wildImp, WildImport)
            else
              if curImport.unimported.exists then
                unimported += curImport.unimported
              loop(ctx)(using outer)
        else loop(ctx)(using outer)
      end loop

      loop(NoContext)
    end resolveRecur

    val savedUnimported = unimported
    unimported = Set.empty
    try resolveRecur(NoType, NothingBound, NoContext)
    finally unimported = savedUnimported
  end resolve

  /** Attribute an identifier consisting of a simple name or wildcard
   *
   *  @param tree      The tree representing the identifier.
   *  Transformations: (1) Prefix class members with this.
   *                   (2) Change imported symbols to selections.
   *                   (3) Change pattern Idents id (but not wildcards) to id @ _
   */
  override def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
    record("typedIdent")
    val name = tree.name
    def kind =
      if name.isTermName then
        if ctx.mode.is(Mode.InCaptureSet) then "capability "
        else ""
      else "type "
    typr.println(s"typed ident $kind$name in ${ctx.owner}")
    if ctx.mode.is(Mode.Pattern) then
      if name == nme.WILDCARD then
        return tree.withType(pt)
      if name == tpnme.WILDCARD then
        return tree.withType(defn.AnyType)
      if untpd.isVarPattern(tree) && name.isTermName then
        return typed(desugar.patternVar(tree), pt)

    // Shortcut for the root package, this is not just a performance
    // optimization, it also avoids forcing imports thus potentially avoiding
    // cyclic references.
    if name == nme.ROOTPKG then
      return checkLegalValue(tree.withType(defn.RootPackage.termRef), pt)

    val rawType = resolve(name, EmptyFlags, EmptyFlags, tree.srcPos)

    def setType(ownType: Type): Tree =
      val tree1 = ownType match
        case ownType: NamedType if !prefixIsElidable(ownType) =>
          ref(ownType).withSpan(tree.span).withAttachmentsFrom(tree)
        case _ =>
          def isScalaModuleRef = ownType match
            case moduleRef: TypeRef if moduleRef.symbol.is(ModuleClass, butNot = JavaDefined) => true
            case _ => false
          if ctx.isJava && isScalaModuleRef then
            cpy.Ident(tree)(tree.name.unmangleClassName).withType(ownType)
          else
            tree.withType(ownType)
      checkLegalValue(toNotNullTermRef(tree1, pt), pt)

    // extensionParam
    def leadParamOf(m: SymDenotation): Symbol =
      def leadParam(paramss: List[List[Symbol]]): Symbol = paramss match
        case (param :: _) :: paramss if param.isType => leadParam(paramss)
        case _ :: (param :: Nil) :: _ if m.name.isRightAssocOperatorName => param
        case (param :: Nil) :: _ => param
        case _ => NoSymbol
      leadParam(m.rawParamss)

    if ctx.mode.is(Mode.InExtensionMethod) then
      rawType match
      case rawType: TermRef
      if rawType.denot.hasAltWith(_.symbol.is(ExtensionMethod)) && !pt.isExtensionApplyProto =>
        val xmethod = ctx.owner.enclosingExtensionMethod
        val xparam  = leadParamOf(xmethod)
        if rawType.denot.hasAltWith: alt =>
              alt.symbol.is(ExtensionMethod)
          && alt.symbol.extensionParam.span == xparam.span // forces alt.symbol (which might be xmethod)
        then
          return typed(untpd.cpy.Select(tree)(untpd.ref(xparam), name), pt)
      case _ =>

    if rawType.exists then
      setType(ensureAccessible(rawType, superAccess = false, tree.srcPos))
    else if name.toTermName == nme.ERROR then
      setType(UnspecifiedErrorType)
    else
      errorTree(tree, MissingIdent(tree, kind, name, pt))
  end typedIdent

  override def typedInfixOp(tree: untpd.InfixOp, pt: Type)(using Context): Tree =
    MagicDesugar.infixOp(tree) match
      case tree1: untpd.InfixOp => super.typedInfixOp(tree1, pt)
      case tree1 => typedUnadapted(tree1, pt)

  /** Map relative imports '.p' to 'p'
   *  Map absolute imports and package clauses `p` to `_root_.p`.
   */
  def anchorQualid(tree: untpd.Tree)(using Context): untpd.Tree = tree match
    case Select(EmptyTree, name) =>
      cpy.Ident(tree)(name)
    case Ident(name) =>
      cpy.Select(tree)(untpd.ref(defn.RootPackage), name)
    case Select(qual, name) =>
      cpy.Select(tree)(anchorQualid(qual), name)
    case _ =>
      tree

  override def typedCase(tree: untpd.CaseDef, sel: Tree, wideSelType: Type, pt: Type)(using Context): CaseDef =
    val originalCtx = ctx
    val gadtCtx: Context = ctx.fresh.setFreshGADTBounds
    val pat1 = typedPattern(tree.pat, wideSelType)(using gadtCtx)
    var rhsCtx = Nullables.caseContext(sel, pat1)(using gadtCtx.fresh.setNewScope)
    if sel.isEmpty && wideSelType.isRef(defn.ThrowableClass) then
      // it's a handler of an Except clause.
      rhsCtx = rhsCtx.withProperty(CaughtExeption, Some(pat1.symbol))
    caseRest(tree, pat1, pt, originalCtx)(using rhsCtx)

  /** Map  `raise`                 to `throw exc` where `exc` is the closest
   *                                              enclosing handled exception
   *  Map  `raise exc from cause`  to `throw exc.initCause(cause)`
   */
  override def typedThrow(tree: untpd.Throw)(using Context): Tree =
    tree.expr match
      case EmptyTree =>
        ctx.property(CaughtExeption) match
          case Some(exc) =>
            val throw1 = untpd.Throw(untpd.ref(exc).withSpan(tree.span))
            super.typedThrow(throw1)
          case None =>
            errorTree(tree, em"raise outside handler needs an exception argument")
      case Thicket(exc :: cause :: Nil) =>
        val exc1 = untpd.Apply(untpd.Select(exc, nme.initCause), cause :: Nil)
        val throw1 = untpd.Throw(exc1).withSpan(tree.span)
        super.typedThrow(throw1)
      case _ =>
        super.typedThrow(tree)


  override
  def typedImportQualifier(imp: untpd.Import, typd: (untpd.Tree, Type) => Tree)(using Context): Tree =
    imp.expr match
      case untpd.EmptyTree =>
        super.typedImportQualifier(imp, typd)
      case _ =>
        typd(anchorQualid(imp.expr), AnySelectionProto)

  override
  def typedRefinedTypeTree(tree: untpd.RefinedTypeTree)(using Context): TypTree =
    val RefinedTypeTree(tpt, refinements) = tree.runtimeChecked

    val refineCls = newRefinedClassSymbol(tree.span).asClass
    val tpt1 = tpt match
      case Typed(id @ Ident(name), tpt1) =>
        refineCls.enter(newSelfSym(refineCls, id.name.asTermName))
        val tpt2 = typedType(tpt1)
        cpy.Typed(tree)(id.withType(tpt2.tpe), tpt2).withType(tpt2.tpe)
      case _ =>
        typedType(tpt)

    def typedRefinement(refine: untpd.Tree)(using Context): Tree =
      refineCls.enter(createSymbol(refine))
      typed(refine)

    val refineCtx = ctx.localContext(tree, refineCls)
    val refinements1: List[Tree] =
      refinements.mapconserve(typedRefinement(_)(using refineCtx))
    assignType(cpy.RefinedTypeTree(tree)(tpt1, refinements1), tpt1, refinements1, refineCls)
  end typedRefinedTypeTree

  override
  def typedPackageId(tree: untpd.Tree)(using Context): untpd.Tree =
    typedExpr(anchorQualid(tree), AnySelectionProto)

  private def isNumericConversion(conv: Symbol)(using Context): Boolean =
    val numericClasses = defn.ScalaExtendedNumericClasses()
    numericClasses.contains(conv.maybeOwner.companionClass)
    && numericClasses.contains(conv.info.finalResultType.classSymbol)

  private def isPredefConversion(conv: Symbol)(using Context): Boolean =
    defn.ScalaPredefModuleClass.derivesFrom(conv.maybeOwner)
    && !conv.hasAnnotation(defn.DeprecatedAnnot)
    && !disabledPredefConversionNames.contains(conv.name)

  /** Don't allow implicit conversions, unless `expected` is an into type. */
  override
  def checkImplicitConversionUseOK(tree: Tree, expected: Type)(using Context): Boolean =
    val sym = tree.symbol
    if expected.isConversionTargetType then true
    else if isNumericConversion(sym) || isPredefConversion(sym) then true
    else
      def conv =
        if sym.is(Implicit) then sym
        else methPart(tree) match
          case Select(qual, _) => qual.symbol.orElse(sym.owner)
          case _ => sym.owner
      if !sym.info.isErroneous then
        report.error(
          em"""Implicit conversion to type $expected is not to an `into[...]` type.
              |Therefore, the implicit conversion ${conv.showLocated} cannot be used""",
          tree.srcPos)
      false

  override def typedDesugared(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
    typedUnadapted(MagicDesugar(tree, pt), pt, locked)

  override def preprocessDef(tree: untpd.DefTree)(using Context): untpd.Tree = tree match
    case tree: untpd.TypeDef if tree.isClassDef =>
      cpy.TypeDef(tree)(tree.name,
        MagicDesugar.preprocessTemplate(tree.rhs.asInstanceOf[Template]))
    case tree: untpd.ModuleDef =>
      cpy.ModuleDef(tree)(tree.name,
      MagicDesugar.preprocessTemplate(tree.impl))
    case _ =>
      tree

  private def adaptStringToChar(tree: Tree, pt: Type)(using Context): Tree = tree match
    case Literal(Constant(str: String))
    if pt.derivesFrom(defn.CharClass) && str.length == 1 =>
      tpd.cpy.Literal(tree)(Constant(str(0)))
    case _ => tree

  /** Convert string character string literals to characters if required by
   *  expected type.
   */
  override def healAdapt(tree: Tree, pt: Type)(using Context): Tree =
    adaptStringToChar(tree, pt)

  /** Convert string character string literals to characters if required by
   *  expected type. Otherwise check equality evidence as usual.
   */
  override protected def checkEqualityEvidence(tree: Tree, pt: Type)(using Context): Tree =
    val adapted = adaptStringToChar(tree, pt)
    if adapted eq tree then super.checkEqualityEvidence(tree, pt)
    else adapted


