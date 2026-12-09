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
import typer.Inferencing.*
import reporting.*
import ErrorReporting.*
import scala.collection.mutable
import util.SrcPos
import annotation.tailrec
import backend.sjs.JSDefinitions
import util.Property

object MagicTyper:
  import Typer.BindingPrec

  /** The closest enclosing caught exception binder */
  private val CaughtExeption: Property.Key[Symbol] = Property.Key()

  private val disabledPredefConversionNames: Set[Name] =
    Set("tuple2ToZippedOps".toTermName, "tuple3ToZippedOps".toTermName)

  case class BindingKind(prec: Typer.BindingPrec, priority: Int, isImport: Boolean = false):
    def exists = priority != 0
    def isExplicit = priority == 3

  val NothingBound = BindingKind(BindingPrec.NothingBound, 0)
  val InPackage = BindingKind(BindingPrec.PackageClause, 1)
  val WildImport = BindingKind(BindingPrec.WildImport, 1, isImport = true)
  val NamedImport = BindingKind(BindingPrec.NamedImport, 3, isImport = true)
  val Inheritance = BindingKind(BindingPrec.Inheritance, 2)
  val Definition = BindingKind(BindingPrec.Definition, 3)

  /** A class to cache toplevel names visible for name resolution once the
   *  definitions of the top level objects have been looked up. Used as an
   *  optimization to avoid fruitless traversals of top-level imports for
   *  ruling out conflicts with definitions from inner scopes.
   */
  class TopLevelNameCache:
    private[MagicTyper] var topCtx: Context = NoContext
    private[MagicTyper] val defined: mutable.Set[TermName] = mutable.Set()

  private def isNumericConversion(conv: Symbol)(using Context): Boolean =
    val numericClasses = defn.ScalaExtendedNumericClasses()
    numericClasses.contains(conv.maybeOwner.companionClass)
    && numericClasses.contains(conv.info.finalResultType.classSymbol)

  /** Is `conv` a conversion defined in the standard library, in package `scala` or one of
   *  its subpackages? Such conversions are extension methods in an older style, which
   *  user code can't add to. Deprecated conversions are excluded.
   */
  private def isStdlibConversion(conv: Symbol)(using Context): Boolean =
    conv.ownersIterator.contains(defn.ScalaPackageClass)
    && !conv.hasAnnotation(defn.DeprecatedAnnot)
    && !disabledPredefConversionNames.contains(conv.name)

  /** The conversion referred to by `ref`: the symbol of `ref` if it is a given or
   *  implicit, otherwise the conversion instance whose `apply` method `ref` is.
   */
  private def conversionOf(ref: TermRef)(using Context): Symbol =
    val sym = ref.symbol
    if sym.isOneOf(GivenOrImplicit) then sym
    else ref.prefix.termSymbol.orElse(sym.owner)

  /** Can the conversion `ref` be applied for expected type `expected`? This is the case
   *  if `expected` is an into type, or the conversion is a numeric widening or comes
   *  from the standard library.
   */
  def isApplicableConversion(ref: Type, expected: Type)(using Context): Boolean =
    expected.isConversionTargetType
    || ref.match
      case ref: TermRef =>
        val conv = conversionOf(ref)
        isNumericConversion(conv) || isStdlibConversion(conv)
      case _ =>
        true

  /** The candidates `cands` of a search for a view to `resType`, without the conversions
   *  that are not applicable for `resType`. If such a candidate is also an extension,
   *  it is kept as an extension only.
   *  The inapplicable conversions are added to the `excluded` buffer.
   */
  def withoutInapplicableConversions(
      cands: List[Implicits.Candidate],
      resType: Type,
      excluded: mutable.ListBuffer[TermRef])(using Context)
      : List[Implicits.Candidate] =
    cands
      .mapConserve: cand =>
        if !cand.isConversion || isApplicableConversion(cand.ref, resType) then cand
        else
          excluded += cand.ref
          cand.copy(kind = cand.kind & ~Implicits.Candidate.Conversion)
      .filterConserve(_.kind != Implicits.Candidate.None)

class MagicTyper(nestingLevel: Int = 0, topNames: MagicTyper.TopLevelNameCache = TopLevelNameCache()) extends Typer(nestingLevel):
  import MagicTyper.*
  import Typer.*
  import tpd.{cpy as _, *}
  import untpd.cpy

  override def newLikeThis(nestingLevel: Int): Typer = MagicTyper(nestingLevel, topNames)

  /** Magic has no `L` suffix for long literals. A whole number literal that
   *  does not fit in an `Int` is a `Long` instead, unless the expected type
   *  determines its type.
   */
  override protected def defaultWholeNumber(digits: String, radix: Int)(using Context): Constant =
    import scala.util.FromDigits.*
    try super.defaultWholeNumber(digits, radix)
    catch case _: NumberTooLarge => Constant(longFromDigits(digits, radix))

  /** A temporary data item valid for a single `findRef`:
   *  The set of all root import symbols that have been
   *  encountered as a qualifier of an import so far.
   *  Note: It would be more proper to move importedFromRoot into typedIdent.
   *  We should check that this has no performance degradation, however.
   */
  private var unimported: Set[Symbol] = Set.empty

  /** The names introduced by-named imports in scopes outside the toplevel module
   *  or owned by the toplevel module, plus the name of the toplevel module itself.
   */
  private def allTopLevelNames(using Context): collection.Set[TermName] =
    assert(ctx.owner.isTopLevelClass)
    if topNames.topCtx ne ctx then
      topNames.topCtx = ctx
      topNames.defined.clear()
      topNames.defined += ctx.owner.name.toTermName
      var curCtx = ctx
      while curCtx.scope ne EmptyScope do
        val curImport = curCtx.importInfoIfImportContext
        if curImport != null then
          for sel <- curImport.selectors do
            topNames.defined += sel.rename.toTermName
        curCtx = curCtx.outer
    topNames.defined

  /** Find the type of an identifier with given `name` in given context `ctx`.
   *   @param name       the name of the identifier
   *   @param required   flags the result's symbol must have
   *   @param excluded   flags the result's symbol must not have
   *   @param pos        indicates position to use for error reporting
   *   @param extMethod  true if `resolve` is called from an expansion of
   *                     an extension method, i.e. when `e.m` is expanded to `m(e)` and
   *                     a reference for `m` is searched.
   */
  private def resolve(name: Name, required: FlagSet, excluded: FlagSet, pos: SrcPos,
      extMethod: Boolean = false)(using Context): Type =
    import BindingKind.*
    val refctx = ctx

    /** A symbol qualifies if it really exists and is not a package class.
     *  Package classes are part of their parent's scope, because otherwise
     *  we could not reload them via `_.member`. On the other hand, accessing a
     *  package as a type from source is always an error.
     */
    def qualifies(denot: Denotation): Boolean =
      reallyExists(denot) && !denot.symbol.is(PackageClass)

    /** Can this scope contain new definitions relative to lastCtx, the context
     *  immediately nested in it? This is the first context where either
     *  the scope or the owner changes.
     */
    def isNewScope(ctx1: Context, ctx2: Context) =
      (ctx1.scope eq EmptyScope) || (ctx1.scope ne ctx2.scope) || (ctx1.owner ne ctx2.owner)

    /** Select import with given name */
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
              report.error(em"reference to `$name` is ambiguous; it is imported twice", pos)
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

    /** Does reference `tp` refer only to inherited symbols? */
    def isInherited(denot: Denotation, curOwner: Symbol) =
      def isCurrent(mbr: SingleDenotation): Boolean =
        !mbr.symbol.exists || mbr.symbol.owner == curOwner
      curOwner.isClass && denot.match
        case denot: SingleDenotation => !isCurrent(denot)
        case denot => !denot.hasAltWith(isCurrent)

    def ambiguous(newFound: Type, newPrec: BindingKind, found: Type, foundPrec: BindingKind, foundCtx: Context)(using Context): Unit =
      if !TypeComparer.isSameRef(newFound, found) then
        report.error(
          AmbiguousReference(name, newPrec.prec, foundPrec.prec, foundCtx,
            isExtension = newFound.termSymbol.is(ExtensionMethod) && found.termSymbol.is(ExtensionMethod)),
          pos)

    def join(ref1: Type, ref2: Type) =
      if TypeComparer.isSameRef(ref1, ref2) then ref1
      else OrType(ref1, ref2, soft = false)

    /** The main name resolution loop. (tail-)recursive instances searches one scope.
     *  The scope might have matching definitions or imports.
     *
     *  @param scopeCtx    The context for the scope to search next.
     *  @param prev        A reference type that was found in a more deeply nested scope,
     *                     or else `NoType` if nothing was found yet.
     *  @param prevKind    The binding kind of the previously found result,
     *                     or else `NothingBound` if nothing was found yet.
     *  @param prevCtx     The context in which the previous result was found,
     *                     or else `NoContext` if nothing was found yet.
     */
    @tailrec def loop(scopeCtx: Context, prev: Type, prevKind: BindingKind, prevCtx: Context): Type =
      var curCtx: Context = scopeCtx
      given [Dummy_so_its_a_Def] => Context = curCtx
      var found: Type = prev
      var foundKind = prevKind
      var foundCtx = prevCtx

      inline def foundHere = foundCtx ne prevCtx

      inline def disambiguate(newFound: Type, newKind: BindingKind): Unit =
        assert(newKind.exists)
        if newKind.priority > foundKind.priority then
          if foundKind.exists && !foundHere then
            ambiguous(newFound, newKind, found, foundKind, foundCtx) // outer beats inner
          else
            found = newFound
            foundKind = newKind
            foundCtx = curCtx
        else if newKind.priority == foundKind.priority && foundHere then
          ambiguous(newFound, newKind, found, foundKind, foundCtx) // conflicting in same scope
        // otherwise, we have same or lower priority in outer scope -> stay with found

      if scopeCtx.scope eq EmptyScope then return found
      // Lookup definition
      val defDenot = curCtx.denotNamed(name, required, excluded)
      if qualifies(defDenot) then
        val curOwner = curCtx.owner
        val found =
          if isSelfDenot(defDenot) then
            curOwner.enclosingClass.thisType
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
          case found: NamedType =>
            if isInherited(found.denot, curOwner) then Inheritance
            else
              val foundFile = found.symbol.associatedFile
              if foundFile != null && foundFile != ctx.source.file then InPackage
              else Definition
          case _ => Definition
        disambiguate(found, foundPrec)

      if found.exists && !foundHere && !extMethod
          && curCtx.owner.isTopLevelClass
          && !allTopLevelNames.contains(name.toTermName)
      then
        // we have found something before coming into the scope
        // of the toplevel class, which would trump all following
        // results since we will not see an explicit result anymore.
        return found

      // Search named imports and populate unimported
      while
        val curImport = curCtx.importInfoIfImportContext
        if curImport != null then
          val namedImp = namedImportRef(curImport)
          if namedImp.exists then
            if extMethod && foundKind == NamedImport then
              found = join(found, namedImp)
            else
              disambiguate(namedImp, NamedImport)

        curCtx = curCtx.outer
        !isNewScope(curCtx, scopeCtx)
      do ()

      if foundKind == Definition || foundKind == NamedImport && !extMethod then
        // highest priority, return found
        found
      else
        if !foundKind.exists
            || !foundKind.isExplicit && foundHere // e.g. inherited in same scope
        then
          // Search wildcard imports
          curCtx = scopeCtx
          while
            val curImport = curCtx.importInfoIfImportContext
            if curImport != null then
              val wildImp = wildImportRef(curImport)
              if wildImp.exists then
                if extMethod && foundKind == WildImport then
                  found = join(found, wildImp)
                else
                  disambiguate(wildImp, WildImport)
                  if curImport.isRootImport then return found
              if curImport.unimported.exists then
                unimported += curImport.unimported

            curCtx = curCtx.outer
            !isNewScope(curCtx, scopeCtx)
          do ()

        loop(curCtx, found, foundKind, foundCtx)
    end loop

    val savedUnimported = unimported
    unimported = Set.empty
    try loop(ctx, NoType, NothingBound, NoContext)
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

  /** Magic has no `abstract override` modifier. Instead, a member of a trait
   *  that calls an abstract member it overrides via `super` is `abstract override`.
   */
  override def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
    val tree1 = super.typedSelect(tree, pt)
    tree1 match
      case Select(Super(_, mix), _) if mix.name.isEmpty && tree1.symbol.is(Deferred) =>
        val cls = ctx.owner.enclosingClass
        if cls.is(Trait) then
          val member = tree1.symbol.overridingSymbol(cls.asClass)
          if member.exists && member.is(Method) then member.setFlag(AbsOverride)
      case _ =>
    tree1

  /** An application `local(e)` of `magic.local` is typed as `e`. Typing it as a call
   *  of the generic method would lose type information: in `xs.map(local(x => f(x)))`,
   *  the element type of the result would be inferred as `Any`, since the result type
   *  of the lambda does not propagate through the type parameter of `local`.
   */
  override def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree = tree match
    case Apply(fn @ untpd.Ident(nme.local), arg :: Nil) if !arg.isInstanceOf[untpd.NamedArg] =>
      val fn1 = typedUnadapted(fn, WildcardType)
      if fn1.symbol == defn.Magic_local then typed(arg, pt)
      else super.typedApply(cpy.Apply(tree)(untpd.TypedSplice(fn1), arg :: Nil), pt)
    case _ =>
      untpd.methPart(tree.fun) match
        case Select(_, nme.CONSTRUCTOR) =>
          addMissingEmptyClause(
            super.typedApply(mapNew(tree, pt, asParent = false).asInstanceOf[Apply], pt))
        case _ =>
          super.typedApply(tree, pt)

  /** If `app` is an apply method call converted from a `new` expression,
   *  add a missing () clause if the created class has only using parameters.
   */
  private def addMissingEmptyClause(app: Tree)(using Context): Tree =
    def onlyUsingApps(app: Tree): Boolean = app match
      case app @ Apply(fn, _) => app.applyKind == ApplyKind.Using && onlyUsingApps(fn)
      case _ => true
    app.tpe.widen match
      case MethodType(Nil) if app.symbol.name == nme.apply && onlyUsingApps(app) =>
        app.appliedToNone
      case _ =>
        app

  private def checkEligibleForNew(tp: Type, asParent: Boolean, pos: SrcPos)(using Context): Type =
    def fail(msg: Message) = errorType(msg, pos)
    if !tp.isValueType
        || !isFullyDefined(tp, ForceDegree.flipBottom)
        || !isSkolemFree(tp)
    then
      fail(em"no expected type for new; a type has to be given explicitly")
    else
      val cref = tp.underlyingClassRef(refinementOK = asParent)
      val csym = cref.typeSymbol
      if !csym.isClass then
        fail(em"$tp is not a class type; cannot be instantiated")
      else if csym.isPrimitiveValueClass || cref.isTopType && !cref.isAnyRef then
        fail(em"$csym cannot be instantiated")
      else if asParent && csym.is(Final) then
        fail(em"$csym is final; cannot create an anonymous subclass")
      else if !asParent && csym.isOneOf(AbstractOrTrait) then
        fail(em"$csym is abstract; cannot be instantiated")
      else
        tp

  private def inferredForEmpty(pt: Type, asParent: Boolean, hasArgs: Boolean, pos: SrcPos)(using Context): untpd.Tree =
    def reduce(tp: Type): Type = tp match
      case OrNull(tp1) => reduce(tp1)
      case AppliedType(tycon, args)
      if hasArgs && args.exists(arg => arg.isInstanceOf[TypeBounds] || !isFullyDefined(arg, ForceDegree.none)) =>
        tycon
      case _ => tp
    val inferredType = checkEligibleForNew(reduce(pt), asParent, pos)
    untpd.TypedSplice(TypeTree(inferredType).withSpan(pos.span))

  /** Map a class instance creation expression new ...
   *   - If the class is missing infer it from the expected type `pt`.
   *   - If the class is defined in Magic, and we are not in an extends clause,
   *     map it to a call of an apply method in the companion object of the class.
   *     Excluded: Module classes, anonymous classes, and enum cases (because
   *     enum's apply method widens the type, so `new Case()` has a more precise
   *     type than `Case()`).
   */
  private def mapNew(tree: untpd.Tree, pt: Type, asParent: Boolean)(using Context): untpd.Tree =
    tree match
    case New(EmptyTree) =>
      cpy.New(tree)(inferredForEmpty(pt, asParent, hasArgs = true, tree.srcPos))
    case tree @ Apply(fn, args) =>
      cpy.Apply(tree)(mapNew(fn, pt, asParent), args)
    case tree @ Select(qual, nme.CONSTRUCTOR) =>
      val qual1 = mapNew(qual, pt, asParent)
      qual1 match
        case New(tpt)
        if !asParent && !ctx.owner.isPrimaryConstructor
          && !ctx.isAfterTyper && !ctx.mode.is(Mode.InAnnotation) =>
          // convert to apply method call if it's a Magic constructor and we are outside its
          // class or companion
          val tpt1 = typedAheadType(tpt)
          if tpt1.tpe.classSymbol.is(Magic, butNot = Module) then
            //println(i"typed ahead: $tpt1: ${tpt1.tpe} ${tpt1.tpe.toString} in ${ctx.owner}")
            val eligible = checkEligibleForNew(tpt1.tpe.etaCollapse, asParent = false, tree.srcPos)
            val clsRef = eligible.underlyingClassRef(refinementOK = false)
            val typeArgs = eligible.dealias.argInfos
            clsRef match
              case clsRef: TypeRef
              if clsRef.symbol.is(Magic, butNot = Module)
                 && !clsRef.symbol.isAnonymousClass
                 && !clsRef.typeSymbol.isEnumCase =>
                val cls = clsRef.symbol
                val modul = cls.companionModule
                if !ctx.owner.isContainedIn(modul.moduleClass) && !ctx.owner.isContainedIn(cls) then
                  val companionRef = TermRef(clsRef.prefix, modul)
                  try
                    val constrRef = untpd.Select(untpd.ref(companionRef).withSpan(tree.span), nme.apply)
                    return (
                      if typeArgs.isEmpty then constrRef
                      else untpd.TypeApply(constrRef, typeArgs.map(untpd.TypeTree))
                    )//.showing(i"xpand $tree --> $result")
                  catch case ex: TypeError =>
                    report.error(em"No constructor method found for $clsRef:\n${ex.getMessage}", tree.srcPos)
              case _ =>
        case _ =>
      cpy.Select(tree)(qual1, tree.name)
    case _ => tree

  override def typedNew(tree: untpd.New, pt: Type)(using Context): Tree = tree.tpt match
    case impl: untpd.Template =>
      val parents1 =
        if impl.parents.isEmpty
        then inferredForEmpty(pt, asParent = true, hasArgs = false, tree.srcPos) :: Nil
        else impl.parents.mapConserve(mapNew(_, pt, asParent = true))
      val impl1 = cpy.Template(impl)(parents = parents1)
      super.typedNew(cpy.New(tree)(impl1), pt)
    case _ =>
      super.typedNew(tree, pt)

  /** In Magic, `l op (a, b)` always passes the tuple `(a, b)` as a single argument */
  override protected def infixOperandIsSingle(using Context): Boolean = true

  override def typedInfixOp(tree: untpd.InfixOp, pt: Type)(using Context): Tree =
    MagicDesugar.infixOp(tree) match
      case tree1: untpd.InfixOp => super.typedInfixOp(tree1, pt)
      case tree1 => typedUnadapted(tree1, pt)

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

  override def typedRefinedTypeTree(tree: untpd.RefinedTypeTree)(using Context): TypTree =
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
  def typedImportQualifier(imp: untpd.Import, typd: (untpd.Tree, Type) => Tree)(using Context): Tree =
    imp.expr match
      case untpd.EmptyTree =>
        super.typedImportQualifier(imp, typd)
      case _ =>
        typd(anchorQualid(imp.expr), AnySelectionProto)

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

  /** The outermost package clause is anchored at the root. A nested package clause,
   *  which the parser generates for each further directory of a source's path, is
   *  relative to its enclosing package.
   */
  override
  def typedPackageId(tree: untpd.Tree)(using Context): untpd.Tree =
    val anchored = if ctx.owner.isEffectiveRoot then anchorQualid(tree) else tree
    typedExpr(anchored, AnySelectionProto)

  private def isNumericConversion(conv: Symbol)(using Context): Boolean =
    val numericClasses = defn.ScalaExtendedNumericClasses()
    numericClasses.contains(conv.maybeOwner.companionClass)
    && numericClasses.contains(conv.info.finalResultType.classSymbol)

  /** Is `conv` a conversion defined in the standard library, in package `scala` or one of
   *  its subpackages? Such conversions are extension methods in an older style, which
   *  user code can't add to. Deprecated conversions are excluded.
   */
  private def isStdlibConversion(conv: Symbol)(using Context): Boolean =
    conv.ownersIterator.contains(defn.ScalaPackageClass)
    && !conv.hasAnnotation(defn.DeprecatedAnnot)
    && !disabledPredefConversionNames.contains(conv.name)

  /** Don't allow implicit conversions, unless `expected` is an into type, or the
   *  conversion is a numeric widening or comes from the standard library.
   *  For a conversion instance, the test looks at the instance, not at its `apply`
   *  method, since the latter can be inherited from `scala.Conversion`.
   */
  override
  def checkImplicitConversionUseOK(tree: Tree, expected: Type)(using Context): Boolean =
    val convRef = methPart(tree).tpe
    if isApplicableConversion(convRef, expected) then true
    else
      convRef match
        case convRef: TermRef if !tree.symbol.info.isErroneous =>
          report.error(
            em"""Implicit conversion to type $expected is not to an `into[...]` type.
                |Therefore, the implicit conversion ${conversionOf(convRef).showLocated} cannot be used""",
            tree.srcPos)
        case _ =>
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
    case tree: untpd.PatDef =>
      cpy.PatDef(tree)(tree.mods, tree.pats.mapConserve(MagicDesugar.bindAsPatterns), tree.tpt, tree.rhs)
    case _ =>
      tree

  /** A synthetic magic apply method clashes with an existing concrete method if
   *  the two types match up to the first term parameter section, or
   *  the two types have the same erasure.
   */
  override def isClashing(denot: SymDenotation)(using Context): Boolean =

    def clashWith(alt: SingleDenotation): Boolean =
      alt.symbol != denot.symbol
      && !alt.symbol.is(Deferred)
      && (TypeComparer.matchesType(denot.info, alt.info, relaxed = true, firstOnly = true)
          || denot.matches(alt)  // full match, rejects denots with same erasure
         )

    def definesMember =
      denot.owner.info.decls.lookupAll(denot.name).exists(clashWith)

    def inheritsConcreteMember =
      denot.owner.asClass.info.parents.exists(parent =>
        parent.member(denot.name).hasAltWith(clashWith))

    super.isClashing(denot)
    || denot.name == nme.apply && denot.symbol.isMagic
        && (definesMember || inheritsConcreteMember)
  end isClashing

  /** In addition to what Typer does:
   *   - Given a `inline val x: T = rhs` if `rhs` is and `T` is a matching non-constant type,
   *     narrow `T` to the type of `rhs`.
   */
  override def postProcessInfo(mdef: MemberDef, sym: Symbol)(using Context): MemberDef =
    super.postProcessInfo(mdef, sym) match
      case vdef: ValDef
      if vdef.symbol.is(Inline)
          && !vdef.tpt.tpe.isInstanceOf[ConstantType]
          && vdef.rhs.tpe.isInstanceOf[ConstantType]
          && vdef.rhs.tpe <:< vdef.tpt.tpe
      =>
        vdef.symbol.info = vdef.rhs.tpe
        tpd.cpy.ValDef(vdef)(tpt = TypeTree(vdef.rhs.tpe).withSpan(vdef.tpt.span))
      case mdef => mdef

  /** A character literal `c'x'` or `c"x"`, which applies the `c` interpolator of
   *  package `magic` to a string with a single character, is the Char constant `'x'`.
   *  This holds for expressions as well as patterns.
   */
  override def typedInterpolated(tree: untpd.InterpolatedString, pt: Type, locked: TypeVars)(using Context) =
    if ctx.mode.is(Mode.Pattern) && tree.id == defn.Magic_c.name then
      // Type the pattern as an expression, and keep the result if it is a character
      // literal. Otherwise, type it as an extractor pattern.
      val exprCtx = ctx.fresh.setNewTyperState().retractMode(Mode.Pattern)
      val expr = typedCharLiteral(tree, pt, locked)(using exprCtx)
      if expr.isInstanceOf[Literal] || expr.symbol == defn.Magic_c then
        exprCtx.typerState.commit()
        expr
      else super.typedInterpolated(tree, pt, locked)
    else typedCharLiteral(tree, pt, locked)

  private def typedCharLiteral(tree: untpd.InterpolatedString, pt: Type, locked: TypeVars)(using Context): Tree =
    super.typedInterpolated(tree, pt, locked) match
      case app: Apply if app.symbol == defn.Magic_c =>
        tree.segments match
          case untpd.Literal(Constant(s: String)) :: Nil =>
            if s.length == 1 then Literal(Constant(s(0))).withSpan(tree.span)
            else
              val found =
                if s.codePointCount(0, s.length) == 1 then
                  "a code point that needs two 16-bit characters was found"
                else s"${s.length} characters were found"
              report.error(em"character literal must consist of a single character, but $found", tree.srcPos)
              app
          case _ =>
            report.error(
              em"'c' interpolator for characters must be followed by a one-character string literal",
              tree.srcPos)
            app
      case tree1 => tree1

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


