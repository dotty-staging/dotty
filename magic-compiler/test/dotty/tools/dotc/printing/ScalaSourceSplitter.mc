# package dotty.tools
# package dotc
# package printing
from .core import *
from .Contexts import *
from .Names import *
from .Flags import *
from .Decorators import *
from .StdNames import nme
from .Comments import Comment
from .ast.untpd import *
from .util import SourceFile

object ScalaSourceSplitter:
    """ The split of a Scala source `Foo.scala` into the sources of its Magic translation.
        A Magic source whose top-level definitions are not all named like the source is
        wrapped in an object of that name, which hides a class `Foo` in it from other
        sources. So if `Foo.scala` defines a class, trait or object `Foo`, its other
        top-level definitions are moved:

         - Classes, traits, objects and enums with another name `Bar` go to a source
           `Bar` of their own, together with their companions.
         - All other definitions go into the companion object of `Foo`, which is created
           if there is none. This includes the definitions that extend a sealed class or
           trait of `Foo.scala` other than `Foo`, and the definitions that contain these
           sealed classes and traits, since a sealed class and its subclasses must be in
           the same source. Sealed classes and their subclasses count also if they are
           nested in the top-level definitions, and subclasses count also if they are
           anonymous.

        A source is not split if the object `Foo` extends one of the definitions that
        would be moved into it.

        Definitions that are private in `Foo.scala` become private to its package, so that
        they are still visible in the other sources of the split. A source that uses
        definitions moved into the companion of `Foo` imports them from it.
    """
    case class Part(name: String, tree: Tree, comments: List[Comment])
    """ A source of a split: its name, its tree, and the comments in it"""

    def split(name: String, tree: Tree, comments: List[Comment])(using Context): List[Part] =
        """ The parts of the Scala source `name.scala` with tree `tree` and comments `comments`.
            The first part is the one named `name`.
        """
        splitter(name, tree, comments).flatMap(_.parts).getOrElse(Part(name, tree, comments) :: Nil)

    case class Move(obj: String, isExtension: Boolean)
    """ A definition that ends up in the object `obj` in the translation, which is not
        where it is in the Scala source. `isExtension` is set for an extension method.
    """

    def movedDefs(name: String, tree: Tree)(using Context): List[(String, Move)] =
        """ The definitions of the Scala source `name.scala` with tree `tree` that end up in
            the object `name` in the translation, with their names. These are the definitions
            that `split` moves into the companion object `name`. If the source is not split
            and its definitions are not all classes and objects named `name`, Magic wraps it
            in an object `name`, and so these are all its definitions.
        """
        match splitter(name, tree, Nil):
        case Some(splitter):
            defs = if splitter.parts.isDefined: splitter.movedDefs else: splitter.wrappedDefs
            [(defName, Move(name, isExtension)) for (defName, isExtension) in defs]
        case `None`: Nil

    type Moved = Map[List[String], Map[String, Move]]
    """ The definitions that end up in another object in the translation, as a map
        from the names of their packages to maps from their names to their moves
    """

    type Members = Map[List[String], Set[String]]
    """ The names of the members of packages and objects, as a map from their paths"""

    def membersIn(tree: Tree)(using Context): Members =
        """ The names of the members of the packages and objects defined in the Scala source
            with tree `tree`, as a map from their paths. Only the members of packages and of
            objects that are members of packages or of such objects are included. The members
            include the extension methods of `extension` clauses.
        """
        members = collection.mutable.Map[List[String], Set[String]]()

        def add(path: List[String], stats: List[Tree]): Unit =
            defs =
                stats.collect:
                    case (stat: MemberDef): stat

            extensionMethods =
                stats.flatMap:
                    case ExtMethods(_, methods):
                        methods.collect:
                            case (meth: MemberDef): meth
                    case _: Nil

            members(path) :=
                members.getOrElse(path, Set.empty) ++ (defs ++ extensionMethods).map(_.name.toString)
            for case (mdef: ModuleDef) in defs: add(path :+ mdef.name.toString, mdef.impl.body)

        def recur(tree: Tree, prefix: List[String]): Unit =
            match tree:
            case PackageDef(pid, stats):
                pkg = prefix ++ pathNames(pid).getOrElse(Nil)
                add(pkg, stats)
                for case (inner: PackageDef) in stats: recur(inner, pkg)
            case _: ()

        recur(tree, Nil)
        members.toMap

    def withMovedReferences(name: String, tree: Tree, moved: Moved, members: Members)(using Context): Tree =
        """ `tree`, the tree of the Scala source `name.scala`, with its references to the
            definitions that end up in another object in the translation redirected to that
            object, its companion, where `moved` gives the moved definitions:
             - A selection `p.D` of a definition `D` of package `p` that is moved into the
               companion `C` becomes `p.C.D`.
             - An import of `D` from `p` becomes an import from `p.C`.
             - A wildcard import from `p` is followed by an import from `p.C` of the moved
               definitions of `p` that the source uses without a prefix.
             - The source imports the moved definitions of the packages of its package
               clauses that it uses without a prefix.
             - A path `p.x` where `p` is a standard library package that a package of the
               sources hides in Magic becomes `scala.p.x`.
            An extension method counts as used if the source selects a member with its name.
            A package is recognized by its name, relative to a package of a package clause
            or absolute. Moved definitions that the source defines or imports by name are not
            imported, where for an extension method other definitions count only if they
            are class members that the source uses where they may be inherited. Neither are
            those whose names a wildcard import of the source may bind, according to
            `members`, since such an import takes precedence over the definitions of a
            package in other sources. Nor are the definitions that the source moves itself
            and uses without a prefix, which `split` imports where needed.
        """
        MovedReferences(name, tree, moved, members).result

    private def splitter(name: String, tree: Tree, comments: List[Comment])(using Context): Option[Splitter] =
        match innermostPackage(tree):
        case Some(pkg) if not pkg.stats.exists(_.isInstanceOf[PackageDef]):
            Some(Splitter(name, tree, pkg, comments))
        case _: `None`

    private def innermostPackage(tree: Tree): Option[PackageDef] =
        """ The innermost of the nested package clauses of `tree`. These are the clauses of a
            source that starts with `package a.b; package c` or similar.
        """
        match tree:
        case PackageDef(_, stats) as pkg:
            match stats.filterNot(isImport):
            case (inner: PackageDef) :: Nil: innermostPackage(inner)
            case _: Some(pkg)
        case _: `None`

    private def isImport(stat: Tree) = stat.isInstanceOf[ImportOrExport]

    private abstract class SourceTraverser extends UntypedTreeTraverser:
        """ A traverser that also visits the annotations of definitions, which
            `UntypedTreeTraverser` skips. Annotations refer to definitions like other code,
            as in `@Category(Array(classOf[BootstrappedOnlyTests]))`.
        """
        override protected def traverseChildren(tree: Tree)(using Context): Unit =
            match tree:
            case (tree: MemberDef): tree.mods.annotations.foreach(traverse)
            case _: ()
            super.traverseChildren(tree)

    private def namesIn(trees: List[Tree])(using Context): Set[String] =
        """ The names of the identifiers and selections in `trees`"""
        names = collection.mutable.Set[String]()

        collect =
            new SourceTraverser:
                def traverse(tree: Tree)(using Context): Unit =
                    match tree:
                    case Ident(name): names += name.toString
                    case Select(_, name): names += name.toString
                    case _: ()
                    traverseChildren(tree)

        trees.foreach(collect.traverse)
        names.toSet

    private class Splitter(name: String, tree: Tree, pkg: PackageDef, comments: List[Comment])(using Context):
        private val stats = pkg.stats
        private val defs = stats.filterNot(isImport)

        private def nameOf(stat: Tree): String =
            """ The name of a top-level definition, or "" for an extension"""
            match stat:
            case (stat: MemberDef): stat.name.toString
            case _: ""

        private def isClassLike(stat: Tree): Boolean =
            match stat:
            case (_: ModuleDef): True
            case TypeDef(_, _: Template): True
            case _: False

        private def template(stat: Tree): Option[Template] =
            match stat:
            case ModuleDef(_, impl): Some(impl)
            case TypeDef(_, impl: Template): Some(impl)
            case _: `None`

        private def parentNames(stat: Tree): Set[String] =
            """ The names in the parents of the class or object `stat`"""
            namesIn(template(stat).toList.flatMap(_.parents))

        private def nestedParentNames(stat: Tree): Set[String] =
            """ The names in the parents of the classes and objects in `stat`, including `stat`
                itself, nested classes and objects, and anonymous classes
            """
            parents = collection.mutable.ListBuffer[Tree]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case (impl: Template): parents ++= impl.parents
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(stat)
            namesIn(parents.toList)

        private def sealedNamesIn(stat: Tree): Set[String] =
            """ The names of the sealed classes and traits in `stat`, including `stat` itself"""
            names = collection.mutable.Set[String]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case (tdef: TypeDef) if tdef.mods.`is`(Sealed): names += tdef.name.toString
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(stat)
            names.toSet

        private val sealedHierarchyNames: Set[String] =
            """ The top-level definitions that contain a sealed class or trait extended in another
                top-level definition, together with the top-level definitions that extend it.
                A sealed class and its subclasses must be in the same source, so these go into the
                companion of the main class. The sealed class and the subclasses can be nested
                in the top-level definitions, and the subclasses can be anonymous.
            """
            result = collection.mutable.Set[String]()
            for container in defs:
                for sealedName in sealedNamesIn(container):
                    for sub in defs:
                        if nameOf(sub) != nameOf(container) and nestedParentNames(sub).contains(sealedName):
                            result += nameOf(container)
                            result += nameOf(sub)
            result.toSet

        private def toCompanion(stat: Tree): Boolean =
            """ Does the definition `stat` have to go into the companion of the main class?"""
            not isClassLike(stat) or sealedHierarchyNames.contains(nameOf(stat))

        private val companionNames: Set[String] =
            """ The names of the definitions that go into the companion. A class or object goes
                there with its companion, and with the type alias of the same name if there is one.
            """
            defs.filter(stat => nameOf(stat) != name and toCompanion(stat)).map(nameOf).toSet

        private def isMain(stat: Tree) = nameOf(stat) == name

        private def isMoved(stat: Tree) =
            not isImport(stat) and not isMain(stat) and companionNames.contains(nameOf(stat))

        private val partNames: List[String] =
            """ The names of the sources of the other classes and objects, in source order"""
            defs.map(nameOf).filter(n => n != name and not companionNames.contains(n)).distinct

        private def packagePrivate(stat: Tree): Tree =
            """ `stat`, private to the package instead of private to the source"""
            match stat:
            case (stat: MemberDef) if stat.mods.`is`(Private) and stat.mods.privateWithin.isEmpty:
                stat.withMods(stat.mods.withPrivateWithin(pkg.pid.name.toTypeName))
            case _: stat

        private def withStats(newStats: List[Tree]): Tree =
            """ `tree` with the statements of the innermost package clause replaced by `newStats`"""
            def rebuild(tree: Tree): Tree =
                match tree:
                case (tree: PackageDef) if tree `eq` pkg: cpy.PackageDef(tree)(tree.pid, newStats)
                case PackageDef(pid, stats) as tree: cpy.PackageDef(tree)(pid, stats.map(rebuild))
                case _: tree

            rebuild(tree)

        private val moved = defs.filter(isMoved).map(packagePrivate)

        private def namedDefs(stats: List[Tree]): List[(String, Boolean)] =
            """ The names of the definitions `stats`, each with a flag telling whether it is
                an extension method
            """
            stats.flatMap:
                case (ext: ExtMethods): ext.methods.map(x => (nameOf(x), True))
                case stat: ((nameOf(stat), False)) :: Nil
            .filter(_._1.nonEmpty)

        def movedDefs: List[(String, Boolean)] = namedDefs(moved)
        """ The names of the members moved into the companion object, each with a flag
            telling whether it is an extension method
        """

        def movedNames: List[String] = movedDefs.map(_._1)
        """ The names of the members moved into the companion object"""

        def wrappedDefs: List[(String, Boolean)] =
            """ The names of the definitions of the source, each with a flag telling whether
                it is an extension method, if Magic wraps the unsplit source in an object named
                like it. It does so unless all definitions are classes or objects with that name.
                A package object is wrapped in an object `package`, which is how Magic expresses
                package objects, so its definitions are not included.
            """
            if name == "package" or defs.forall(stat => isMain(stat) and isClassLike(stat)): Nil
            else: namedDefs(defs)

        private def usedMoved(stats: List[Tree]): List[String] =
            """ The names of the members moved into the companion object that are used by `stats`"""
            namesIn(stats).intersect(movedNames.toSet).toList.sorted

        private def withImport(stats: List[Tree], users: List[Tree]): List[Tree] =
            """ `stats`, preceded by an import of the members of the companion object it uses"""
            match usedMoved(users):
            case Nil: stats
            case used:
                sels = used.map(n => ImportSelector(Ident(n.toTermName)))
                val (imports, rest) = stats.span(isImport)
                imports ::: Import(Ident(name.toTermName), sels) :: rest

        private def mainPart: Tree =
            """ The main part: the imports, the definitions named like the source, and their
                companion object with the moved definitions.
            """
            companion =
                defs.collectFirst:
                    case (mdef: ModuleDef) if mdef.name.toString == name: mdef

            def withMoved(mdef: ModuleDef): ModuleDef =
                impl = mdef.impl
                body = (impl.body ++ moved).sortBy(stat => if stat.span.exists: stat.span.start else: Int.MaxValue)
                cpy.ModuleDef(mdef)(mdef.name, cpy.Template(impl)(body = body))

            newCompanion =
                if moved.isEmpty or companion.isDefined: Nil
                else: ModuleDef(name.toTermName, Template(emptyConstructor, Nil, Nil, EmptyValDef, moved)) :: Nil

            newStats =
                stats.flatMap: stat =>
                    if isImport(stat): stat :: Nil
                    else if isMain(stat):
                        match stat:
                        case (mdef: ModuleDef) if moved.nonEmpty: withMoved(mdef) :: Nil
                        case (stat: TypeDef) if isClassLike(stat): stat :: newCompanion
                        case stat: stat :: Nil
                    else: Nil

            users =
                newStats.filter:
                    case (mdef: ModuleDef): mdef.name.toString != name
                    case stat: not isImport(stat)

            withStats(withImport(newStats, users))

        private def otherPart(partName: String): Tree =
            """ The part of the classes and objects named `partName`"""
            partDefs = defs.filter(nameOf(_) == partName).map(packagePrivate)
            withStats(withImport(stats.filter(isImport) ++ partDefs, partDefs))

        private def commentsOf(partName: String): List[Comment] =
            """ The part names of the comments. A comment belongs to the first top-level
                statement that ends after its start, except that a comment on the line where
                the previous statement ends belongs to that statement. Comments after the last
                statement belong to the main part.
            """
            source = tree.source
            def line(offset: Int) = source.offsetToLine(offset)

            def ownerName(c: Comment): String =
                start = c.span.start
                i = stats.indexWhere(stat => stat.span.exists and start < stat.span.end)

                owner =
                    if i < 0: `None`
                    else if i > 0 and stats(i - 1).span.exists and start >= stats(i - 1).span.end and line(start) == line(stats(i - 1).span.end - 1):
                        Some(stats(i - 1))
                    else: Some(stats(i))

                match owner:
                case Some(stat) if not isImport(stat) and not isMain(stat) and not isMoved(stat): nameOf(stat)
                case _: name

            comments.filter(ownerName(_) == partName)

        private def isCyclic: Boolean =
            """ Does the main object extend a definition that would be moved into it?"""
            defs.exists:
                case (mdef: ModuleDef): isMain(mdef) and parentNames(mdef).exists(companionNames.contains)
                case _: False

        def parts: Option[List[Part]] =
            if not defs.exists(stat => isMain(stat) and isClassLike(stat)): `None`
            else if moved.isEmpty and partNames.isEmpty: `None`
            else if isCyclic: `None`
            else:
                Some:
                    Part(name, mainPart, commentsOf(name)) :: partNames.map(n => Part(n, otherPart(n), commentsOf(n)))
    end Splitter

    private def pathNames(tree: Tree): Option[List[String]] =
        """ The names of path `tree`, as in `a.b.c`"""
        match tree:
        case Ident(name): Some(name.toString :: Nil)
        case Select(qual, name): pathNames(qual).map(_ :+ name.toString)
        case _: `None`

    private class MovedReferences(name: String, tree: Tree, moved: Moved, members: Members)(using Context):
        """ See `withMovedReferences`"""
        private val clausePackages: List[List[String]] =
            """ The packages of the nested package clauses of the source, innermost first"""
            def recur(tree: Tree, prefix: List[String]): List[List[String]] =
                match tree:
                case PackageDef(pid, stats):
                    pkg = prefix ++ pathNames(pid).getOrElse(Nil)
                    match stats.filterNot(isImport):
                    case (inner: PackageDef) :: Nil: recur(inner, pkg) :+ pkg
                    case _: pkg :: Nil
                case _: Nil

            recur(tree, Nil)

        private def movedOf(pkg: List[String]): Map[String, Move] = moved.getOrElse(pkg, Map.empty)
        """ The moved definitions of package `pkg`"""

        private def movedByOthers(pkg: List[String]): Map[String, Move] =
            """ The moved definitions of package `pkg`, except those that the source moves"""
            if clausePackages.headOption.contains(pkg): movedOf(pkg).filter((_, move) => move.obj != name)
            else: movedOf(pkg)

        private def packageNamed(names: List[String]): Option[List[String]] =
            """ The package with moved definitions that the path with names `names` refers to.
                The path is relative to a package of a package clause, absolute, possibly with
                a leading `_root_`, or starts with an alias of a package.
            """
            match names:
            case "_root_" :: absolute: Some(absolute).filter(moved.contains)
            case alias :: rest if packageAliases.contains(alias):
                Some(packageAliases(alias) ++ rest).filter(moved.contains)
            case _: (clausePackages.map(_ ++ names) :+ names).find(moved.contains)

        private lazy val packageAliases: Map[String, List[String]] =
            """ The aliases of packages with moved definitions that are imported by renaming,
                as in `import a.{b => c}`, together with the names of the packages
            """
            aliases = collection.mutable.Map[String, List[String]]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case Import(qual, sels):
                            for prefix in pathNames(qual).toList:
                                for sel in sels:
                                    for case Ident(alias) in sel.renamed :: Nil:
                                        for pkg in (clausePackages.map(_ ++ prefix) :+ prefix).map(_ :+ sel.imported.name.toString).find(moved.contains):
                                            aliases(alias.toString) := pkg
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            aliases.toMap

        private val localNames: Set[String] =
            """ The names that the source defines or imports by name"""
            names = collection.mutable.Set[String]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case (tree: MemberDef): names += tree.name.toString
                        case Import(_, sels):
                            for sel in sels:
                                if not sel.isWildcard and not sel.isGiven:
                                    names += sel.imported.name.toString
                                    match sel.renamed:
                                    case Ident(rename): names += rename.toString
                                    case _: ()
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            names.toSet

        private val namesHidingExtensions: Set[String] =
            """ The names that the source imports by name or defines as extension methods or
                at package level. Only these hide a moved extension method of the same name,
                since extension methods are resolved ignoring other definitions, as in
                `self.superType.derivesFromCapTrait(cls)` in a class with a method
                `derivesFromCapTrait`.
            """
            names = collection.mutable.Set[String]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case PackageDef(_, stats): for case (stat: MemberDef) in stats: names += stat.name.toString
                        case ExtMethods(_, methods): for case (meth: MemberDef) in methods: names += meth.name.toString
                        case Import(_, sels):
                            for sel in sels:
                                if not sel.isWildcard and not sel.isGiven:
                                    names += sel.imported.name.toString
                                    match sel.renamed:
                                    case Ident(rename): names += rename.toString
                                    case _: ()
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            names.toSet

        private val wildcardImportPaths: List[List[String]] =
            """ The paths of the packages and objects that the source imports with wildcard
                imports. An imported path is resolved relative to the packages of the package
                clauses, to the paths of preceding imports, or as an absolute path.
            """
            namedImports = collection.mutable.Map[String, List[String]]()
            wildcardImports = collection.mutable.ListBuffer[List[String]]()

            def resolve(names: List[String]): Option[List[String]] =
                match names:
                case "_root_" :: absolute: Some(absolute)
                case first :: rest if namedImports.contains(first): Some(namedImports(first) ++ rest)
                case _:
                    (clausePackages.map(_ ++ names) ++ wildcardImports.map(_ ++ names) :+ names).find(members.contains)

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case Import(qual, sels):
                            for path in pathNames(qual).flatMap(resolve):
                                for sel in sels:
                                    if sel.isWildcard: wildcardImports += path
                                    else:
                                        importedPath = path :+ sel.imported.name.toString
                                        if members.contains(importedPath):
                                            alias =
                                                match sel.renamed:
                                                case Ident(rename): rename.toString
                                                case _: sel.imported.name.toString

                                            namedImports(alias) := importedPath
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            wildcardImports.toList

        private val wildcardImportedNames: Set[String] =
            """ The names that the wildcard imports of the source may bind"""
            wildcardImportPaths.flatMap(members.getOrElse(_, Set.empty)).toSet

        private def isHiddenScalaPackage(name: String): Boolean =
            """ Is `name`, a prefix of a path in the source, a package of the standard library
                that is hidden in Magic by a package of the sources with the same name? This is
                the case for `util` in `util.Properties` in a source with package clauses
                `package dotty.tools; package dotc.config`: In Scala, it refers to `scala.util`,
                since `dotty.tools` has no member `util`. But in Magic, the members of all
                enclosing packages are visible, including `dotty.tools.dotc.util`.
            """
            enclosing = clausePackages.headOption.getOrElse(Nil).inits.toList.filter(_.nonEmpty)
            enclosing.exists(pkg => members.contains(pkg :+ name)) and not members.contains(name :: Nil) and not clausePackages.exists(pkg => members.contains(pkg :+ name)) and not wildcardImportPaths.exists(path => members.contains(path :+ name)) and not localNames.contains(name)
            and not patternBoundNames.contains(name)

        private lazy val patternBoundNames: Set[String] =
            """ The names of the variables bound in the patterns of the source, including the
                patterns of generators such as `x <- xs`
            """
            names = collection.mutable.Set[String]()

            addPattern =
                UntypedDeepFolder[Unit]: (_, t) =>
                    match t:
                    case Bind(name, _): names += name.toString
                    case Ident(name) if name.isTermName: names += name.toString
                    case _: ()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case GenFrom(pat, _, _): addPattern((), pat)
                        case GenAlias(pat, _): addPattern((), pat)
                        case CaseDef(pat, _, _): addPattern((), pat)
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            names.toSet

        private val unqualifiedNames: Set[String] =
            """ The names that the source uses without a prefix"""
            names = collection.mutable.Set[String]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case Ident(name): names += name.toString
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            names.toSet

        private val selectedNames: Set[String] =
            """ The names of the members that the source selects"""
            names = collection.mutable.Set[String]()

            collect =
                new SourceTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case Select(_, name): names += name.toString
                        case _: ()
                        traverseChildren(tree)

            collect.traverse(tree)
            names.toSet

        private def isUsed(defName: String, move: Move): Boolean =
            """ Is the moved definition `defName` used by the source without a prefix?"""
            unqualifiedNames.contains(defName) or move.isExtension and selectedNames.contains(defName)

        private val inheritedMemberNames: Set[String] =
            """ The names of the members of the classes and traits of the source that the
                source uses without a prefix outside of the classes and traits that define
                them. These are references to members that may be inherited.
            """
            memberNames = collection.mutable.Set[String]()
            val `uses` = collection.mutable.ListBuffer[(String, List[Set[String]])]()

            collect =
                new SourceTraverser:
                    var enclosing: List[Set[String]] := Nil  # the members of the enclosing classes

                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case TypeDef(_, impl: Template):
                            members =
                                impl.body.collect:
                                    case (stat: MemberDef): stat.name.toString
                                .toSet

                            memberNames ++= members
                            saved = enclosing
                            enclosing := members :: enclosing
                            try: traverseChildren(tree)
                            finally: enclosing := saved
                        case Ident(name): `uses` += (name.toString, enclosing)
                        case _: traverseChildren(tree)

            collect.traverse(tree)
            `uses`.collect:
                case (name, enclosing) if not enclosing.exists(_.contains(name)): name
            .filter(memberNames.contains).toSet

        private def isHidden(defName: String, move: Move): Boolean =
            """ Does a definition or named import of the source hide the moved definition
                `defName`? Of the other definitions of the source, a class member hides a
                moved extension method only if the source uses it where it may be inherited,
                since an import would clash with the inherited member there.
            """
            if move.isExtension:
                namesHidingExtensions.contains(defName) or inheritedMemberNames.contains(defName)
            else: localNames.contains(defName)

        private val importedAfterWildcard = collection.mutable.Set[String]()
        """ The names imported by the imports added after wildcard imports"""

        private def importsOfUsed(qual: Option[Tree], movedHere: Map[String, Move]): List[Tree] =
            """ Imports from the companions in `movedHere` of the definitions in it that the
                source uses without a prefix, where `qual` is the prefix of the companions
            """
            used =
                movedHere.filter: (defName, move) =>
                    isUsed(defName, move) and not isHidden(defName, move)
                    and not importedAfterWildcard.contains(defName)

            used.keys.toList.groupBy(movedHere(_).obj).toList.sortBy(_._1).map: (companion, names) =>
                companionRef = qual.fold(Ident(companion.toTermName))(Select(_, companion.toTermName))
                Import(companionRef, names.sorted.map(n => ImportSelector(Ident(n.toTermName))))

        private def redirectImports(stats: List[Tree]): List[Tree] =
            """ `stats` with imports from packages with moved definitions redirected"""
            stats.flatMap:
                case Import(qual, sels) as imp:
                    match pathNames(qual).flatMap(packageNamed):
                    case Some(pkg) if movedOf(pkg).nonEmpty:
                        movedHere = movedOf(pkg)
                        val (movedSels, otherSels) =
                            sels.partition: sel =>
                                not sel.isWildcard and not sel.isGiven and movedHere.contains(sel.imported.name.toString)

                        fromCompanions =
                            movedSels.groupBy(sel => movedHere(sel.imported.name.toString).obj).toList.sortBy(_._1).map: (companion, sels) =>
                                Import(Select(qual, companion.toTermName), sels)

                        afterWildcard =
                            if sels.exists(_.isWildcard):
                                imports = importsOfUsed(Some(qual), movedHere.filter((n, _) => movedByOthers(pkg).contains(n)))
                                for case Import(_, sels) in imports:
                                    for sel in sels: importedAfterWildcard += sel.imported.name.toString
                                imports
                            else: Nil

                        kept = if otherSels.isEmpty: Nil else: cpy.Import(imp)(qual, otherSels) :: Nil
                        kept ++ fromCompanions ++ afterWildcard
                    case _: imp :: Nil
                case stat: stat :: Nil

        private object redirect extends UntypedTreeMap:
            override def transform(tree: Tree)(using Context): Tree =
                match tree:
                case Select(Ident(name) as id, selName) if isHiddenScalaPackage(name.toString):
                    cpy.Select(tree)(Select(Ident(nme.scala), name).withSpan(id.span), selName)
                case Select(qual, selName):
                    qual1 = transform(qual)
                    match pathNames(qual).flatMap(packageNamed).flatMap(movedOf(_).get(selName.toString)):
                    case Some(move): cpy.Select(tree)(Select(qual1, move.obj.toTermName).withSpan(qual.span), selName)
                    case `None`: cpy.Select(tree)(qual1, selName)
                case (tree: PackageDef):
                    tree1 = super.transform(tree).asInstanceOf[PackageDef]
                    cpy.PackageDef(tree1)(tree.pid, redirectImports(tree1.stats))  # `pid` is not looked up in scope
                case (tree: Template):
                    tree1 = super.transform(tree).asInstanceOf[Template]
                    cpy.Template(tree1)(body = redirectImports(tree1.body))
                case (tree: Block):
                    tree1 = super.transform(tree).asInstanceOf[Block]
                    cpy.Block(tree1)(redirectImports(tree1.stats), tree1.expr)
                case (tree: MemberDef):
                    # `UntypedTreeMap` does not transform the annotations of definitions
                    tree1 = super.transform(tree).asInstanceOf[MemberDef]
                    tree1.withMods(tree1.mods.withAnnotations(tree1.mods.annotations.mapConserve(transform)))
                case _: super.transform(tree)

        private def withImports(tree: Tree, imports: List[Tree]): Tree =
            """ `tree` with `imports` added at the start of its innermost package clause. They
                come before the other imports, which may refer to what they import.
            """
            match tree:
            case PackageDef(pid, stats) as tree:
                match stats.filterNot(isImport):
                case (inner: PackageDef) :: Nil:
                    cpy.PackageDef(tree)(
                        pid,
                        stats.map(stat => if stat `eq` inner: withImports(inner, imports) else: stat)
                    )
                case _: cpy.PackageDef(tree)(pid, imports ++ stats)
            case _: tree

        def result: Tree =
            redirected = redirect.transform(tree)

            clauseImports =
                clausePackages.flatMap: pkg =>
                    importsOfUsed(`None`, movedByOthers(pkg).filter((n, _) => not wildcardImportedNames.contains(n)))

            withImports(redirected, clauseImports)
    end MovedReferences
end ScalaSourceSplitter
