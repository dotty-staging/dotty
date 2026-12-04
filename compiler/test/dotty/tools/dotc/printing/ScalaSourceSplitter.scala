package dotty.tools
package dotc
package printing

import core.*
import Contexts.*
import Names.*
import Flags.*
import Decorators.*
import StdNames.nme
import Comments.Comment
import ast.untpd.*
import util.SourceFile

/** The split of a Scala source `Foo.scala` into the sources of its Magic translation.
 *  A Magic source whose top-level definitions are not all named like the source is
 *  wrapped in an object of that name, which hides a class `Foo` in it from other
 *  sources. So if `Foo.scala` defines a class, trait or object `Foo`, its other
 *  top-level definitions are moved:
 *
 *   - Classes, traits, objects and enums with another name `Bar` go to a source
 *     `Bar` of their own, together with their companions.
 *   - All other definitions go into the companion object of `Foo`, which is created
 *     if there is none. This includes the definitions that extend a sealed class or
 *     trait of `Foo.scala` other than `Foo`, and the definitions that contain these
 *     sealed classes and traits, since a sealed class and its subclasses must be in
 *     the same source. Sealed classes and their subclasses count also if they are
 *     nested in the top-level definitions, and subclasses count also if they are
 *     anonymous.
 *
 *  A source is not split if the object `Foo` extends one of the definitions that
 *  would be moved into it.
 *
 *  Definitions that are private in `Foo.scala` become private to its package, so that
 *  they are still visible in the other sources of the split. A source that uses
 *  definitions moved into the companion of `Foo` imports them from it.
 */
object ScalaSourceSplitter:

  /** A source of a split: its name, its tree, and the comments in it */
  case class Part(name: String, tree: Tree, comments: List[Comment])

  /** The parts of the Scala source `name.scala` with tree `tree` and comments `comments`.
   *  The first part is the one named `name`.
   */
  def split(name: String, tree: Tree, comments: List[Comment])(using Context): List[Part] =
    splitter(name, tree, comments).flatMap(_.parts).getOrElse(Part(name, tree, comments) :: Nil)

  /** A definition that ends up in the object `obj` in the translation, which is not
   *  where it is in the Scala source. `isExtension` is set for an extension method.
   */
  case class Move(obj: String, isExtension: Boolean)

  /** The definitions of the Scala source `name.scala` with tree `tree` that end up in
   *  the object `name` in the translation, with their names. These are the definitions
   *  that `split` moves into the companion object `name`. If the source is not split
   *  and its definitions are not all classes and objects named `name`, Magic wraps it
   *  in an object `name`, and so these are all its definitions.
   */
  def movedDefs(name: String, tree: Tree)(using Context): List[(String, Move)] =
    splitter(name, tree, Nil) match
      case Some(splitter) =>
        val defs = if splitter.parts.isDefined then splitter.movedDefs else splitter.wrappedDefs
        for (defName, isExtension) <- defs yield defName -> Move(name, isExtension)
      case None => Nil

  /** The definitions that end up in another object in the translation, as a map
   *  from the names of their packages to maps from their names to their moves
   */
  type Moved = Map[List[String], Map[String, Move]]

  /** The names of the members of packages and objects, as a map from their paths */
  type Members = Map[List[String], Set[String]]

  /** The names of the members of the packages and objects defined in the Scala source
   *  with tree `tree`, as a map from their paths. Only the members of packages and of
   *  objects that are members of packages or of such objects are included. The members
   *  include the extension methods of `extension` clauses.
   */
  def membersIn(tree: Tree)(using Context): Members =
    val members = collection.mutable.Map[List[String], Set[String]]()
    def add(path: List[String], stats: List[Tree]): Unit =
      val defs = stats.collect { case stat: MemberDef => stat }
      val extensionMethods = stats.flatMap:
        case ExtMethods(_, methods) => methods.collect { case meth: MemberDef => meth }
        case _ => Nil
      members(path) = members.getOrElse(path, Set.empty) ++ (defs ++ extensionMethods).map(_.name.toString)
      for case mdef: ModuleDef <- defs do add(path :+ mdef.name.toString, mdef.impl.body)
    def recur(tree: Tree, prefix: List[String]): Unit = tree match
      case PackageDef(pid, stats) =>
        val pkg = prefix ++ pathNames(pid).getOrElse(Nil)
        add(pkg, stats)
        for case inner: PackageDef <- stats do recur(inner, pkg)
      case _ =>
    recur(tree, Nil)
    members.toMap

  /** `tree`, the tree of the Scala source `name.scala`, with its references to the
   *  definitions that end up in another object in the translation redirected to that
   *  object, its companion, where `moved` gives the moved definitions:
   *   - A selection `p.D` of a definition `D` of package `p` that is moved into the
   *     companion `C` becomes `p.C.D`.
   *   - An import of `D` from `p` becomes an import from `p.C`.
   *   - A wildcard import from `p` is followed by an import from `p.C` of the moved
   *     definitions of `p` that the source uses without a prefix.
   *   - The source imports the moved definitions of the packages of its package
   *     clauses that it uses without a prefix.
   *   - A path `p.x` where `p` is a standard library package that a package of the
   *     sources hides in Magic becomes `scala.p.x`.
   *  An extension method counts as used if the source selects a member with its name.
   *  A package is recognized by its name, relative to a package of a package clause
   *  or absolute. Moved definitions that the source defines or imports by name are not
   *  imported, where for an extension method other definitions count only if they
   *  are class members that the source uses where they may be inherited. Neither are
   *  those whose names a wildcard import of the source may bind, according to
   *  `members`, since such an import takes precedence over the definitions of a
   *  package in other sources. Nor are the definitions that the source moves itself
   *  and uses without a prefix, which `split` imports where needed.
   */
  def withMovedReferences(name: String, tree: Tree, moved: Moved, members: Members)(using Context): Tree =
    MovedReferences(name, tree, moved, members).result

  private def splitter(name: String, tree: Tree, comments: List[Comment])(using Context): Option[Splitter] =
    innermostPackage(tree) match
      case Some(pkg) if !pkg.stats.exists(_.isInstanceOf[PackageDef]) =>
        Some(Splitter(name, tree, pkg, comments))
      case _ => None

  /** The innermost of the nested package clauses of `tree`. These are the clauses of a
   *  source that starts with `package a.b; package c` or similar.
   */
  private def innermostPackage(tree: Tree): Option[PackageDef] = tree match
    case pkg @ PackageDef(_, stats) =>
      stats.filterNot(isImport) match
        case (inner: PackageDef) :: Nil => innermostPackage(inner)
        case _ => Some(pkg)
    case _ => None

  private def isImport(stat: Tree) = stat.isInstanceOf[ImportOrExport]

  /** A traverser that also visits the annotations of definitions, which
   *  `UntypedTreeTraverser` skips. Annotations refer to definitions like other code,
   *  as in `@Category(Array(classOf[BootstrappedOnlyTests]))`.
   */
  private abstract class SourceTraverser extends UntypedTreeTraverser:
    override protected def traverseChildren(tree: Tree)(using Context): Unit =
      tree match
        case tree: MemberDef => tree.mods.annotations.foreach(traverse)
        case _ =>
      super.traverseChildren(tree)

  /** The names of the identifiers and selections in `trees` */
  private def namesIn(trees: List[Tree])(using Context): Set[String] =
    val names = collection.mutable.Set[String]()
    val collect = new SourceTraverser:
      def traverse(tree: Tree)(using Context): Unit =
        tree match
          case Ident(name) => names += name.toString
          case Select(_, name) => names += name.toString
          case _ =>
        traverseChildren(tree)
    trees.foreach(collect.traverse)
    names.toSet

  private class Splitter(name: String, tree: Tree, pkg: PackageDef, comments: List[Comment])(using Context):
    private val stats = pkg.stats
    private val defs = stats.filterNot(isImport)

    /** The name of a top-level definition, or "" for an extension */
    private def nameOf(stat: Tree): String = stat match
      case stat: MemberDef => stat.name.toString
      case _ => ""

    private def isClassLike(stat: Tree): Boolean = stat match
      case _: ModuleDef => true
      case TypeDef(_, _: Template) => true
      case _ => false

    private def template(stat: Tree): Option[Template] = stat match
      case ModuleDef(_, impl) => Some(impl)
      case TypeDef(_, impl: Template) => Some(impl)
      case _ => None

    /** The names in the parents of the class or object `stat` */
    private def parentNames(stat: Tree): Set[String] =
      namesIn(template(stat).toList.flatMap(_.parents))

    /** The names in the parents of the classes and objects in `stat`, including `stat`
     *  itself, nested classes and objects, and anonymous classes
     */
    private def nestedParentNames(stat: Tree): Set[String] =
      val parents = collection.mutable.ListBuffer[Tree]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case impl: Template => parents ++= impl.parents
            case _ =>
          traverseChildren(tree)
      collect.traverse(stat)
      namesIn(parents.toList)

    /** The names of the sealed classes and traits in `stat`, including `stat` itself */
    private def sealedNamesIn(stat: Tree): Set[String] =
      val names = collection.mutable.Set[String]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case tdef: TypeDef if tdef.mods.is(Sealed) => names += tdef.name.toString
            case _ =>
          traverseChildren(tree)
      collect.traverse(stat)
      names.toSet

    /** The top-level definitions that contain a sealed class or trait extended in another
     *  top-level definition, together with the top-level definitions that extend it.
     *  A sealed class and its subclasses must be in the same source, so these go into the
     *  companion of the main class. The sealed class and the subclasses can be nested
     *  in the top-level definitions, and the subclasses can be anonymous.
     */
    private val sealedHierarchyNames: Set[String] =
      val result = collection.mutable.Set[String]()
      for
        container <- defs
        sealedName <- sealedNamesIn(container)
        sub <- defs
        if nameOf(sub) != nameOf(container) && nestedParentNames(sub).contains(sealedName)
      do
        result += nameOf(container)
        result += nameOf(sub)
      result.toSet

    /** Does the definition `stat` have to go into the companion of the main class? */
    private def toCompanion(stat: Tree): Boolean =
      !isClassLike(stat) || sealedHierarchyNames.contains(nameOf(stat))

    /** The names of the definitions that go into the companion. A class or object goes
     *  there with its companion, and with the type alias of the same name if there is one.
     */
    private val companionNames: Set[String] =
      defs.filter(stat => nameOf(stat) != name && toCompanion(stat)).map(nameOf).toSet

    private def isMain(stat: Tree) = nameOf(stat) == name
    private def isMoved(stat: Tree) = !isImport(stat) && !isMain(stat) && companionNames.contains(nameOf(stat))

    /** The names of the sources of the other classes and objects, in source order */
    private val partNames: List[String] =
      defs.map(nameOf).filter(n => n != name && !companionNames.contains(n)).distinct

    /** `stat`, private to the package instead of private to the source */
    private def packagePrivate(stat: Tree): Tree = stat match
      case stat: MemberDef if stat.mods.is(Private) && stat.mods.privateWithin.isEmpty =>
        stat.withMods(stat.mods.withPrivateWithin(pkg.pid.name.toTypeName))
      case _ => stat

    /** `tree` with the statements of the innermost package clause replaced by `newStats` */
    private def withStats(newStats: List[Tree]): Tree =
      def rebuild(tree: Tree): Tree = tree match
        case tree: PackageDef if tree eq pkg => cpy.PackageDef(tree)(tree.pid, newStats)
        case tree @ PackageDef(pid, stats) => cpy.PackageDef(tree)(pid, stats.map(rebuild))
        case _ => tree
      rebuild(tree)

    private val moved = defs.filter(isMoved).map(packagePrivate)

    /** The names of the definitions `stats`, each with a flag telling whether it is
     *  an extension method
     */
    private def namedDefs(stats: List[Tree]): List[(String, Boolean)] = stats.flatMap:
      case ext: ExtMethods => ext.methods.map(nameOf(_) -> true)
      case stat => (nameOf(stat) -> false) :: Nil
    .filter(_._1.nonEmpty)

    /** The names of the members moved into the companion object, each with a flag
     *  telling whether it is an extension method
     */
    def movedDefs: List[(String, Boolean)] = namedDefs(moved)

    /** The names of the members moved into the companion object */
    def movedNames: List[String] = movedDefs.map(_._1)

    /** The names of the definitions of the source, each with a flag telling whether
     *  it is an extension method, if Magic wraps the unsplit source in an object named
     *  like it. It does so unless all definitions are classes or objects with that name.
     *  A package object is wrapped in an object `package`, which is how Magic expresses
     *  package objects, so its definitions are not included.
     */
    def wrappedDefs: List[(String, Boolean)] =
      if name == "package" || defs.forall(stat => isMain(stat) && isClassLike(stat)) then Nil
      else namedDefs(defs)

    /** The names of the members moved into the companion object that are used by `stats` */
    private def usedMoved(stats: List[Tree]): List[String] =
      namesIn(stats).intersect(movedNames.toSet).toList.sorted

    /** `stats`, preceded by an import of the members of the companion object it uses */
    private def withImport(stats: List[Tree], users: List[Tree]): List[Tree] =
      usedMoved(users) match
        case Nil => stats
        case used =>
          val sels = used.map(n => ImportSelector(Ident(n.toTermName)))
          val (imports, rest) = stats.span(isImport)
          imports ::: Import(Ident(name.toTermName), sels) :: rest

    /** The main part: the imports, the definitions named like the source, and their
     *  companion object with the moved definitions.
     */
    private def mainPart: Tree =
      val companion = defs.collectFirst { case mdef: ModuleDef if mdef.name.toString == name => mdef }
      def withMoved(mdef: ModuleDef): ModuleDef =
        val impl = mdef.impl
        val body = (impl.body ++ moved).sortBy(stat => if stat.span.exists then stat.span.start else Int.MaxValue)
        cpy.ModuleDef(mdef)(mdef.name, cpy.Template(impl)(body = body))
      val newCompanion =
        if moved.isEmpty || companion.isDefined then Nil
        else ModuleDef(name.toTermName, Template(emptyConstructor, Nil, Nil, EmptyValDef, moved)) :: Nil
      val newStats = stats.flatMap: stat =>
        if isImport(stat) then stat :: Nil
        else if isMain(stat) then stat match
          case mdef: ModuleDef if moved.nonEmpty => withMoved(mdef) :: Nil
          case stat: TypeDef if isClassLike(stat) => stat :: newCompanion
          case stat => stat :: Nil
        else Nil
      val users = newStats.filter:
        case mdef: ModuleDef => mdef.name.toString != name
        case stat => !isImport(stat)
      withStats(withImport(newStats, users))

    /** The part of the classes and objects named `partName` */
    private def otherPart(partName: String): Tree =
      val partDefs = defs.filter(nameOf(_) == partName).map(packagePrivate)
      withStats(withImport(stats.filter(isImport) ++ partDefs, partDefs))

    /** The part names of the comments. A comment belongs to the first top-level
     *  statement that ends after its start, except that a comment on the line where
     *  the previous statement ends belongs to that statement. Comments after the last
     *  statement belong to the main part.
     */
    private def commentsOf(partName: String): List[Comment] =
      val source = tree.source
      def line(offset: Int) = source.offsetToLine(offset)
      def ownerName(c: Comment): String =
        val start = c.span.start
        val i = stats.indexWhere(stat => stat.span.exists && start < stat.span.end)
        val owner =
          if i < 0 then None
          else if i > 0 && stats(i - 1).span.exists && start >= stats(i - 1).span.end
              && line(start) == line(stats(i - 1).span.end - 1)
          then Some(stats(i - 1))
          else Some(stats(i))
        owner match
          case Some(stat) if !isImport(stat) && !isMain(stat) && !isMoved(stat) => nameOf(stat)
          case _ => name
      comments.filter(ownerName(_) == partName)

    /** Does the main object extend a definition that would be moved into it? */
    private def isCyclic: Boolean =
      defs.exists:
        case mdef: ModuleDef => isMain(mdef) && parentNames(mdef).exists(companionNames.contains)
        case _ => false

    def parts: Option[List[Part]] =
      if !defs.exists(stat => isMain(stat) && isClassLike(stat)) then None
      else if moved.isEmpty && partNames.isEmpty then None
      else if isCyclic then None
      else Some:
        Part(name, mainPart, commentsOf(name))
        :: partNames.map(n => Part(n, otherPart(n), commentsOf(n)))
  end Splitter

  /** The names of path `tree`, as in `a.b.c` */
  private def pathNames(tree: Tree): Option[List[String]] = tree match
    case Ident(name) => Some(name.toString :: Nil)
    case Select(qual, name) => pathNames(qual).map(_ :+ name.toString)
    case _ => None

  /** See `withMovedReferences` */
  private class MovedReferences(name: String, tree: Tree, moved: Moved, members: Members)(using Context):

    /** The packages of the nested package clauses of the source, innermost first */
    private val clausePackages: List[List[String]] =
      def recur(tree: Tree, prefix: List[String]): List[List[String]] = tree match
        case PackageDef(pid, stats) =>
          val pkg = prefix ++ pathNames(pid).getOrElse(Nil)
          stats.filterNot(isImport) match
            case (inner: PackageDef) :: Nil => recur(inner, pkg) :+ pkg
            case _ => pkg :: Nil
        case _ => Nil
      recur(tree, Nil)

    /** The moved definitions of package `pkg` */
    private def movedOf(pkg: List[String]): Map[String, Move] = moved.getOrElse(pkg, Map.empty)

    /** The moved definitions of package `pkg`, except those that the source moves */
    private def movedByOthers(pkg: List[String]): Map[String, Move] =
      if clausePackages.headOption.contains(pkg) then movedOf(pkg).filter((_, move) => move.obj != name)
      else movedOf(pkg)

    /** The package with moved definitions that the path with names `names` refers to.
     *  The path is relative to a package of a package clause, absolute, possibly with
     *  a leading `_root_`, or starts with an alias of a package.
     */
    private def packageNamed(names: List[String]): Option[List[String]] = names match
      case "_root_" :: absolute => Some(absolute).filter(moved.contains)
      case alias :: rest if packageAliases.contains(alias) => Some(packageAliases(alias) ++ rest).filter(moved.contains)
      case _ => (clausePackages.map(_ ++ names) :+ names).find(moved.contains)

    /** The aliases of packages with moved definitions that are imported by renaming,
     *  as in `import a.{b => c}`, together with the names of the packages
     */
    private lazy val packageAliases: Map[String, List[String]] =
      val aliases = collection.mutable.Map[String, List[String]]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case Import(qual, sels) =>
              for
                prefix <- pathNames(qual).toList
                sel <- sels
                case Ident(alias) <- sel.renamed :: Nil
                pkg <- (clausePackages.map(_ ++ prefix) :+ prefix).map(_ :+ sel.imported.name.toString).find(moved.contains)
              do aliases(alias.toString) = pkg
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      aliases.toMap

    /** The names that the source defines or imports by name */
    private val localNames: Set[String] =
      val names = collection.mutable.Set[String]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case tree: MemberDef => names += tree.name.toString
            case Import(_, sels) =>
              for sel <- sels if !sel.isWildcard && !sel.isGiven do
                names += sel.imported.name.toString
                sel.renamed match
                  case Ident(rename) => names += rename.toString
                  case _ =>
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      names.toSet

    /** The names that the source imports by name or defines as extension methods or
     *  at package level. Only these hide a moved extension method of the same name,
     *  since extension methods are resolved ignoring other definitions, as in
     *  `self.superType.derivesFromCapTrait(cls)` in a class with a method
     *  `derivesFromCapTrait`.
     */
    private val namesHidingExtensions: Set[String] =
      val names = collection.mutable.Set[String]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case PackageDef(_, stats) =>
              for case stat: MemberDef <- stats do names += stat.name.toString
            case ExtMethods(_, methods) =>
              for case meth: MemberDef <- methods do names += meth.name.toString
            case Import(_, sels) =>
              for sel <- sels if !sel.isWildcard && !sel.isGiven do
                names += sel.imported.name.toString
                sel.renamed match
                  case Ident(rename) => names += rename.toString
                  case _ =>
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      names.toSet

    /** The paths of the packages and objects that the source imports with wildcard
     *  imports. An imported path is resolved relative to the packages of the package
     *  clauses, to the paths of preceding imports, or as an absolute path.
     */
    private val wildcardImportPaths: List[List[String]] =
      val namedImports = collection.mutable.Map[String, List[String]]()
      val wildcardImports = collection.mutable.ListBuffer[List[String]]()
      def resolve(names: List[String]): Option[List[String]] = names match
        case "_root_" :: absolute => Some(absolute)
        case first :: rest if namedImports.contains(first) => Some(namedImports(first) ++ rest)
        case _ => (clausePackages.map(_ ++ names) ++ wildcardImports.map(_ ++ names) :+ names).find(members.contains)
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case Import(qual, sels) =>
              for path <- pathNames(qual).flatMap(resolve); sel <- sels do
                if sel.isWildcard then wildcardImports += path
                else
                  val importedPath = path :+ sel.imported.name.toString
                  if members.contains(importedPath) then
                    val alias = sel.renamed match
                      case Ident(rename) => rename.toString
                      case _ => sel.imported.name.toString
                    namedImports(alias) = importedPath
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      wildcardImports.toList

    /** The names that the wildcard imports of the source may bind */
    private val wildcardImportedNames: Set[String] =
      wildcardImportPaths.flatMap(members.getOrElse(_, Set.empty)).toSet

    /** Is `name`, a prefix of a path in the source, a package of the standard library
     *  that is hidden in Magic by a package of the sources with the same name? This is
     *  the case for `util` in `util.Properties` in a source with package clauses
     *  `package dotty.tools; package dotc.config`: In Scala, it refers to `scala.util`,
     *  since `dotty.tools` has no member `util`. But in Magic, the members of all
     *  enclosing packages are visible, including `dotty.tools.dotc.util`.
     */
    private def isHiddenScalaPackage(name: String): Boolean =
      val enclosing = clausePackages.headOption.getOrElse(Nil).inits.toList.filter(_.nonEmpty)
      enclosing.exists(pkg => members.contains(pkg :+ name))
      && !members.contains(name :: Nil)
      && !clausePackages.exists(pkg => members.contains(pkg :+ name))
      && !wildcardImportPaths.exists(path => members.contains(path :+ name))
      && !localNames.contains(name)
      && !patternBoundNames.contains(name)

    /** The names of the variables bound in the patterns of the source, including the
     *  patterns of generators such as `x <- xs`
     */
    private lazy val patternBoundNames: Set[String] =
      val names = collection.mutable.Set[String]()
      val addPattern = UntypedDeepFolder[Unit]: (_, t) =>
        t match
          case Bind(name, _) => names += name.toString
          case Ident(name) if name.isTermName => names += name.toString
          case _ =>
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case GenFrom(pat, _, _) => addPattern((), pat)
            case GenAlias(pat, _) => addPattern((), pat)
            case CaseDef(pat, _, _) => addPattern((), pat)
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      names.toSet

    /** The names that the source uses without a prefix */
    private val unqualifiedNames: Set[String] =
      val names = collection.mutable.Set[String]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case Ident(name) => names += name.toString
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      names.toSet

    /** The names of the members that the source selects */
    private val selectedNames: Set[String] =
      val names = collection.mutable.Set[String]()
      val collect = new SourceTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case Select(_, name) => names += name.toString
            case _ =>
          traverseChildren(tree)
      collect.traverse(tree)
      names.toSet

    /** Is the moved definition `defName` used by the source without a prefix? */
    private def isUsed(defName: String, move: Move): Boolean =
      unqualifiedNames.contains(defName) || move.isExtension && selectedNames.contains(defName)

    /** The names of the members of the classes and traits of the source that the
     *  source uses without a prefix outside of the classes and traits that define
     *  them. These are references to members that may be inherited.
     */
    private val inheritedMemberNames: Set[String] =
      val memberNames = collection.mutable.Set[String]()
      val uses = collection.mutable.ListBuffer[(String, List[Set[String]])]()
      val collect = new SourceTraverser:
        var enclosing: List[Set[String]] = Nil // the members of the enclosing classes
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case TypeDef(_, impl: Template) =>
              val members = impl.body.collect { case stat: MemberDef => stat.name.toString }.toSet
              memberNames ++= members
              val saved = enclosing
              enclosing = members :: enclosing
              try traverseChildren(tree) finally enclosing = saved
            case Ident(name) =>
              uses += ((name.toString, enclosing))
            case _ =>
              traverseChildren(tree)
      collect.traverse(tree)
      uses.collect { case (name, enclosing) if !enclosing.exists(_.contains(name)) => name }
        .filter(memberNames.contains).toSet

    /** Does a definition or named import of the source hide the moved definition
     *  `defName`? Of the other definitions of the source, a class member hides a
     *  moved extension method only if the source uses it where it may be inherited,
     *  since an import would clash with the inherited member there.
     */
    private def isHidden(defName: String, move: Move): Boolean =
      if move.isExtension then
        namesHidingExtensions.contains(defName) || inheritedMemberNames.contains(defName)
      else localNames.contains(defName)

    /** The names imported by the imports added after wildcard imports */
    private val importedAfterWildcard = collection.mutable.Set[String]()

    /** Imports from the companions in `movedHere` of the definitions in it that the
     *  source uses without a prefix, where `qual` is the prefix of the companions
     */
    private def importsOfUsed(qual: Option[Tree], movedHere: Map[String, Move]): List[Tree] =
      val used = movedHere.filter: (defName, move) =>
        isUsed(defName, move) && !isHidden(defName, move) && !importedAfterWildcard.contains(defName)
      used.keys.toList.groupBy(movedHere(_).obj).toList.sortBy(_._1).map: (companion, names) =>
        val companionRef = qual.fold(Ident(companion.toTermName))(Select(_, companion.toTermName))
        Import(companionRef, names.sorted.map(n => ImportSelector(Ident(n.toTermName))))

    /** `stats` with imports from packages with moved definitions redirected */
    private def redirectImports(stats: List[Tree]): List[Tree] = stats.flatMap:
      case imp @ Import(qual, sels) =>
        pathNames(qual).flatMap(packageNamed) match
          case Some(pkg) if movedOf(pkg).nonEmpty =>
            val movedHere = movedOf(pkg)
            val (movedSels, otherSels) = sels.partition: sel =>
              !sel.isWildcard && !sel.isGiven && movedHere.contains(sel.imported.name.toString)
            val fromCompanions =
              movedSels.groupBy(sel => movedHere(sel.imported.name.toString).obj).toList.sortBy(_._1)
                .map((companion, sels) => Import(Select(qual, companion.toTermName), sels))
            val afterWildcard =
              if sels.exists(_.isWildcard) then
                val imports = importsOfUsed(Some(qual), movedHere.filter((n, _) => movedByOthers(pkg).contains(n)))
                for case Import(_, sels) <- imports; sel <- sels do
                  importedAfterWildcard += sel.imported.name.toString
                imports
              else Nil
            val kept = if otherSels.isEmpty then Nil else cpy.Import(imp)(qual, otherSels) :: Nil
            kept ++ fromCompanions ++ afterWildcard
          case _ => imp :: Nil
      case stat => stat :: Nil

    private object redirect extends UntypedTreeMap:
      override def transform(tree: Tree)(using Context): Tree = tree match
        case Select(id @ Ident(name), selName) if isHiddenScalaPackage(name.toString) =>
          cpy.Select(tree)(Select(Ident(nme.scala), name).withSpan(id.span), selName)
        case Select(qual, selName) =>
          val qual1 = transform(qual)
          pathNames(qual).flatMap(packageNamed).flatMap(movedOf(_).get(selName.toString)) match
            case Some(move) =>
              cpy.Select(tree)(Select(qual1, move.obj.toTermName).withSpan(qual.span), selName)
            case None => cpy.Select(tree)(qual1, selName)
        case tree: PackageDef =>
          val tree1 = super.transform(tree).asInstanceOf[PackageDef]
          cpy.PackageDef(tree1)(tree.pid, redirectImports(tree1.stats)) // `pid` is not looked up in scope
        case tree: Template =>
          val tree1 = super.transform(tree).asInstanceOf[Template]
          cpy.Template(tree1)(body = redirectImports(tree1.body))
        case tree: Block =>
          val tree1 = super.transform(tree).asInstanceOf[Block]
          cpy.Block(tree1)(redirectImports(tree1.stats), tree1.expr)
        case tree: MemberDef =>
          // `UntypedTreeMap` does not transform the annotations of definitions
          val tree1 = super.transform(tree).asInstanceOf[MemberDef]
          tree1.withMods(tree1.mods.withAnnotations(tree1.mods.annotations.mapConserve(transform)))
        case _ => super.transform(tree)

    /** `tree` with `imports` added at the start of its innermost package clause. They
     *  come before the other imports, which may refer to what they import.
     */
    private def withImports(tree: Tree, imports: List[Tree]): Tree = tree match
      case tree @ PackageDef(pid, stats) =>
        stats.filterNot(isImport) match
          case (inner: PackageDef) :: Nil =>
            cpy.PackageDef(tree)(pid, stats.map(stat => if stat eq inner then withImports(inner, imports) else stat))
          case _ =>
            cpy.PackageDef(tree)(pid, imports ++ stats)
      case _ => tree

    def result: Tree =
      val redirected = redirect.transform(tree)
      val clauseImports = clausePackages.flatMap: pkg =>
        importsOfUsed(None, movedByOthers(pkg).filter((n, _) => !wildcardImportedNames.contains(n)))
      withImports(redirected, clauseImports)
  end MovedReferences
end ScalaSourceSplitter
