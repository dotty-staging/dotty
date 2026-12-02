package dotty.tools
package dotc
package printing

import core.*
import Contexts.*
import Names.*
import Flags.*
import Decorators.*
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
 *     trait of `Foo.scala` other than `Foo`, and these sealed classes and traits,
 *     since a sealed class and its subclasses must be in the same source.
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
    val unsplit = Part(name, tree, comments) :: Nil
    innermostPackage(tree) match
      case Some(pkg) if !pkg.stats.exists(_.isInstanceOf[PackageDef]) =>
        Splitter(name, tree, pkg, comments).parts.getOrElse(unsplit)
      case _ => unsplit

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

  /** The names of the identifiers and selections in `trees` */
  private def namesIn(trees: List[Tree])(using Context): Set[String] =
    val names = collection.mutable.Set[String]()
    val collect = new UntypedTreeTraverser:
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

    /** The sealed classes and traits of the source that are extended in the source */
    private val sealedParents: Set[String] =
      val sealedNames = defs.collect { case stat: TypeDef if stat.mods.is(Sealed) => stat.name.toString }.toSet
      defs.flatMap(parentNames).toSet.intersect(sealedNames)

    /** Does the definition `stat` have to go into the companion of the main class? */
    private def toCompanion(stat: Tree): Boolean =
      !isClassLike(stat)
      || sealedParents.contains(nameOf(stat))
      || parentNames(stat).exists(sealedParents.contains)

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

    /** The names of the members moved into the companion object that are used by `stats` */
    private def usedMoved(stats: List[Tree]): List[String] =
      val movedNames = moved.flatMap:
        case ext: ExtMethods => ext.methods.map(nameOf)
        case stat => nameOf(stat) :: Nil
      .toSet
      namesIn(stats).intersect(movedNames).toList.sorted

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
end ScalaSourceSplitter
