# package dotty.tools
# package dotc
# package core
from .Names import *
from .NameOps import *
from .StdNames import *
from .NameTags import *
from .Contexts import *
from .Decorators import *
from scala.annotation.internal import sharable

object NameKinds:
    """ Defines possible kinds of NameInfo of a derived name"""
    # These are sharable since all NameKinds are created eagerly at the start of the program
    # before any concurrent threads are forked. for this to work, NameKinds should never
    # be created lazily or in modules that start running after compilers are forked.
    @sharable private val simpleNameKinds = new Array[ClassifiedNameKind](64)
    @sharable private val qualifiedNameKinds = new Array[QualifiedNameKind](64)
    @sharable private val numberedNameKinds = new Array[NumberedNameKind](64)
    @sharable private val uniqueNameKinds = util.EqHashMap[TermName, UniqueNameKind]()

    abstract class NameInfo:
        """ A class for the info stored in a derived name"""
        def kind: NameKind
        def mkString(underlying: TermName): String
        open def map(f: SimpleName => SimpleName): NameInfo = self

    abstract class NameKind(open val tag: Int):
        """ An abstract base class of classes that define the kind of a derived name info"""
        private val _self_ : {self} = self

        type ThisInfo <: Info
        """ The info class defined by this kind"""

        open class Info extends NameInfo:
            """ A simple info type; some subclasses of Kind define more refined versions"""
            val self: ThisInfo
            open def kind: NameKind = _self_
            open def mkString(underlying: TermName): String = _self_.mkString(underlying, self)
            override open def toString: String = infoString

        open def definesNewName: Boolean = False
        """ Does this kind define logically a new name (respectively qualified name)?
            Tested by the `replace` and `collect` combinators of class `Name`.
        """

        open def definesQualifiedName: Boolean = False

        open def unmangle(name: SimpleName): TermName = name
        """ Unmangle simple name `name` into a name of this kind, or return
            original name if this is not possible.
        """

        def mkString(underlying: TermName, info: ThisInfo): String
        """ Turn a name of this kind consisting of an `underlying` prefix
            and the given `info` into a string. Used to turn structured into
            simple name.
        """

        def infoString: String
        """ A string used for displaying the structure of a name"""

    object SimpleNameKind extends NameKind(UTF8):
        private val _self_ : {self} = self
        type ThisInfo = Info
        val info: Info = new Info
        def mkString(underlying: TermName, info: ThisInfo): Nothing = unsupported("mkString")
        def infoString: Nothing = unsupported("infoString")

    abstract class ClassifiedNameKind(tag: Int, open val infoString: String) extends NameKind(tag):
        """ The kind of names that add a simple classification to an underlying name."""
        type ThisInfo = Info
        open val info: Info = new Info

        open def apply(underlying: TermName): TermName = underlying.derived(info)
        """ Build a new name of this kind from an underlying name"""

        open def unapply(name: DerivedName): Option[TermName] =
            """ Extractor operation for names of this kind"""
            # `eq` since `Info` has no `equals` override; avoids the virtual dispatch on this hot path
            if name.info `eq` info: Some(name.underlying) else: `None`

        simpleNameKinds(tag) := (self: @unchecked)

    open class PrefixNameKind(tag: Int, prefix: String, optInfoString: String = "") extends ClassifiedNameKind(tag, if (optInfoString.isEmpty): s"Prefix {prefix}" else: optInfoString):
        """ The kind of names that get formed by adding a prefix to an underlying name"""
        open def mkString(underlying: TermName, info: ThisInfo): String =
            underlying.qualToString(_.toString, n => prefix + n.toString)

        override open def unmangle(name: SimpleName): TermName =
            if (name.startsWith(prefix)): apply(name.drop(prefix.length).asSimpleName) else: name

    open class SuffixNameKind(tag: Int, suffix: String, optInfoString: String = "") extends ClassifiedNameKind(tag, if (optInfoString.isEmpty): s"Suffix {suffix}" else: optInfoString):
        """ The kind of names that get formed by appending a suffix to an underlying name"""
        open def mkString(underlying: TermName, info: ThisInfo): String =
            underlying.qualToString(_.toString, n => n.toString + suffix)

        override open def unmangle(name: SimpleName): TermName =
            if (name.endsWith(suffix)): apply(name.take(name.length - suffix.length).asSimpleName) else: name

    trait QualifiedInfo extends NameInfo:
        """ A base trait for infos that define an additional selector name"""
        val name: SimpleName

    open class QualifiedNameKind(tag: Int, open val separator: String) extends NameKind(tag):
        """ The kind of qualified names, consisting of an underlying name as a prefix,
            followed by a separator, followed by a simple selector name.

            A qualified name always constitutes a new name, different from its underlying name.
        """
        type ThisInfo = QualInfo

        case class QualInfo(name: SimpleName) extends Info, QualifiedInfo:
            override def map(f: SimpleName => SimpleName): NameInfo = new QualInfo(f(name))
            override def toString: String = s"{infoString} {name}"
            override def hashCode: Int = name.hashCode * 31 + kind.hashCode

        open def apply(qual: TermName, name: SimpleName): TermName = qual.derived(new QualInfo(name))

        open def apply(qual: TermName, name: TermName): TermName =
            """ Overloaded version used only for ExpandedName and TraitSetterName.
                Needed because the suffix of an expanded name may itself be expanded.
                For example, look at javap of scala.App.initCode
            """
            name.replace:
                case (name: SimpleName): apply(qual, name)
                case AnyQualifiedName(_, _): apply(qual, name.toSimpleName)

        open def unapply(name: DerivedName): Option[(TermName, SimpleName)] =
            match name:
            case DerivedName(qual, info: QualInfo): Some((qual, info.name))
            case _: `None`

        override open def definesNewName: Boolean = True
        override open def definesQualifiedName: Boolean = True

        open def mkString(underlying: TermName, info: ThisInfo): String =
            s"{underlying}{separator}{info.name}"

        open def infoString: String = s"Qualified {separator}"
        qualifiedNameKinds(tag) := (self: @unchecked)

    object AnyQualifiedName:
        """ An extractor for qualified names of an arbitrary kind"""
        def unapply(name: DerivedName): Option[(TermName, SimpleName)] =
            match name:
            case DerivedName(qual, info: QualifiedInfo): Some((name.underlying, info.name))
            case _: `None`

    trait NumberedInfo extends NameInfo:
        """ A base trait for infos that contain a number"""
        def num: Int

    abstract class NumberedNameKind(tag: Int, open val infoString: String) extends NameKind(tag):
        """ The kind of numbered names consisting of an underlying name and a number"""
        private val _self_ : {self} = self
        type ThisInfo = NumberedInfo

        case class NumberedInfo(num: Int) extends Info, NameKinds.NumberedInfo:
            override def toString: String = s"{infoString} {num}"
            override def hashCode: Int = num * 31 + kind.hashCode

        open def apply(qual: TermName, num: Int): TermName = qual.derived(new NumberedInfo(num))

        open def unapply(name: DerivedName): Option[(TermName, Int)] =
            match name:
            case DerivedName(underlying, info: NumberedInfo) if info.kind.tag == self.tag:
                Some((underlying, info.num))
            case _: `None`

        #[protected]# open def skipSeparatorAndNum(name: SimpleName, separator: String): Int =
            var i := name.length
            while i > 0 and name(i - 1).isDigit: i -= 1
            if i >= separator.length and i < name.length and name.sliceToString(i - separator.length, i) == separator:
                i
            else: -1

        numberedNameKinds(tag) := (self: @unchecked)

    object AnyNumberedName:
        """ An extractor for numbered names of arbitrary kind"""
        def unapply(name: DerivedName): Option[(TermName, Int)] =
            match name:
            case DerivedName(qual, info: NumberedInfo): Some((qual, info.num))
            case _: `None`

    case class UniqueNameKind(separator: String) extends NumberedNameKind(UNIQUE, s"Unique {separator}"):
        """ The kind of unique names that consist of an underlying name (can be empty),
            a separator indicating the class of unique name, and a unique number.

            A unique name always constitutes a new name, different from its underlying name.
        """
        override def definesNewName: Boolean = True
        val separatorName = separator.toTermName

        def mkString(underlying: TermName, info: ThisInfo): String =
            safePrefix = str.sanitize(underlying.toString) + separator
            safePrefix + info.num

        def fresh(prefix: TermName = EmptyTermName)(using Context): TermName =
            """ Generate fresh unique term name of this kind with given prefix name"""
            ctx.compilationUnit.freshNames.newName(prefix, self)

        def fresh(prefix: TypeName)(using Context): TypeName =
            """ Generate fresh unique type name of this kind with given prefix name"""
            fresh(prefix.toTermName).toTypeName

        uniqueNameKinds(separatorName) := (self: @unchecked)

    object AnyUniqueName:
        """ An extractor for unique names of arbitrary kind"""
        def unapply(name: DerivedName): Option[(TermName, TermName, Int)] =
            match name:
            case DerivedName(qual, info: NumberedInfo):
                match info.kind:
                case (unique: UniqueNameKind): Some((qual, unique.separatorName, info.num))
                case _: `None`
            case _: `None`

    open class UniqueNameKindWithUnmangle(separator: String) extends UniqueNameKind(separator):
        """ Unique names that can be unmangled"""
        override open def unmangle(name: SimpleName): TermName =
            i = skipSeparatorAndNum(name, separator)
            if i > 0:
                index = name.drop(i).toString.toInt
                original = name.take(i - separator.length).asTermName
                apply(original, index)
            else: name

    val QualifiedName: QualifiedNameKind = new QualifiedNameKind(QUALIFIED, ".")
    """ Names of the form `prefix . name`"""

    val FlatName: QualifiedNameKind = new QualifiedNameKind(FLATTENED, "$")
    """ Names of the form `prefix $ name` that are constructed as a result of flattening"""

    val ExpandPrefixName: QualifiedNameKind = new QualifiedNameKind(EXPANDPREFIX, "$")
    """ Names of the form `prefix $ name` that are prefixes of expanded names"""

    val ExpandedName: QualifiedNameKind =
        """ Expanded names of the form `prefix $$ name`."""
        new QualifiedNameKind(EXPANDED, str.EXPAND_SEPARATOR):
            private val FalseSuper = termName("$$super")
            private val FalseSuperLength = FalseSuper.length

            override def unmangle(name: SimpleName): TermName =
                var i := name.lastIndexOfSlice(str.EXPAND_SEPARATOR)
                if (i < 0): name
                else:
                    # Hack to make super accessors from traits work. They would otherwise fail because of #765
                    # The problem is that in `x$$super$$plus` the expansion prefix needs to be `x`
                    # instead of `x$$super`.
                    if (i > FalseSuperLength and name.slice(i - FalseSuperLength, i) == FalseSuper):
                        i -= FalseSuper.length
                    apply(name.take(i).asTermName, name.drop(i + str.EXPAND_SEPARATOR.length).asSimpleName)

    val TraitSetterName: QualifiedNameKind =
        new QualifiedNameKind(TRAITSETTER, str.TRAIT_SETTER_SEPARATOR)
    """ Expanded names of the form `prefix $_setter_$ name`. These only occur in Scala2."""

    val UniqueName: UniqueNameKind =
        """ Unique names of the form `prefix $ n` or `$ n $`"""
        new UniqueNameKind("$"):
            override def mkString(underlying: TermName, info: ThisInfo) =
                if (underlying.isEmpty): "$" + info.num + "$" else: super.mkString(underlying, info)

    val ContextBoundParamName: UniqueNameKind = new UniqueNameKindWithUnmangle("evidence$")
    """ The name of the term parameter generated for a context bound:

        ```
            def foo[T: A](...): ...
        ```

        becomes:

        ```
            def foo[T](...)(using evidence$1: A[T]): ...
        ```

        The `evidence$` prefix is a convention copied from Scala 2.
    """

    val ContextFunctionParamName: UniqueNameKind =
        """ The name of an inferred contextual function parameter:

            ```
                val x: A ?=> B = b
                val f: (x: A) ?=> B = b
            ```

            becomes:

            ```
                val x: A ?=> B = (contextual$1: A) ?=> b
                val f: (x: A) ?=> B = (xcontextual$1: A) ?=> b
            ```
        """
        new UniqueNameKind("contextual$"):
            override def mkString(underlying: TermName, info: ThisInfo): String =
                if not underlying.isEmpty: str.sanitize(underlying.toString) else: separator + info.num

    val CanThrowEvidenceName: UniqueNameKind = new UniqueNameKind("canThrow$")
    """ Other unique names"""

    val TryOwnerName: UniqueNameKind = new UniqueNameKind("try$")
    val TempResultName: UniqueNameKind = new UniqueNameKind("ev$")
    val DepParamName: UniqueNameKind = new UniqueNameKind("(param)")
    val LazyImplicitName: UniqueNameKind = new UniqueNameKind("$_lazy_implicit_$")
    val LazyLocalName: UniqueNameKind = new UniqueNameKind("$lzy")
    val LazyLocalInitName: UniqueNameKind = new UniqueNameKind("$lzyINIT")
    val LazyFieldOffsetName: UniqueNameKind = new UniqueNameKind("$OFFSET")
    val LazyBitMapName: UniqueNameKind = new UniqueNameKind(nme.BITMAP_PREFIX.toString)
    val NonLocalReturnKeyName: UniqueNameKind = new UniqueNameKind("nonLocalReturnKey")
    val WildcardParamName: UniqueNameKind = new UniqueNameKind("_$")
    val TailLabelName: UniqueNameKind = new UniqueNameKind("tailLabel")
    val TailLocalName: UniqueNameKind = new UniqueNameKind("$tailLocal")
    val TailTempName: UniqueNameKind = new UniqueNameKind("$tmp")
    val ExceptionBinderName: UniqueNameKind = new UniqueNameKind("ex")
    val ExistentialBinderName: UniqueNameKind = new UniqueNameKind("ex$")
    val SkolemName: UniqueNameKind = new UniqueNameKind("?")
    val CapsetName: UniqueNameKind = new UniqueNameKind("'s")
    val SuperArgName: UniqueNameKind = new UniqueNameKind("$superArg$")
    val DocArtifactName: UniqueNameKind = new UniqueNameKind("$doc")
    val UniqueInlineName: UniqueNameKind = new UniqueNameKind("$i")
    val InlineScrutineeName: UniqueNameKind = new UniqueNameKind("$scrutinee")
    val InlineBinderName: UniqueNameKind = new UniqueNameKind("$proxy")
    val MacroNames: UniqueNameKind = new UniqueNameKind("$macro$")
    val UniqueExtMethName: UniqueNameKind = new UniqueNameKindWithUnmangle("$extension")

    val PatMatStdBinderName: UniqueNameKind = new UniqueNameKind("x")
    """ Kinds of unique names generated by the pattern matcher"""

    val PatMatAltsName: UniqueNameKind = new UniqueNameKind("matchAlts")
    val PatMatResultName: UniqueNameKind = new UniqueNameKind("matchResult")
    val PatMatGivenVarName: UniqueNameKind = new UniqueNameKind("$given")
    val LocalOptInlineLocalObj: UniqueNameKind = new UniqueNameKind("ilo")
    val BoundaryName: UniqueNameKind = new UniqueNameKind("boundary")

    val DefaultGetterName: NumberedNameKind =
        """ The kind of names of default argument getters"""
        new NumberedNameKind(DEFAULTGETTER, "DefaultGetter"):
            def mkString(underlying: TermName, info: ThisInfo) =
                prefix = if (underlying.isConstructorName): nme.DEFAULT_GETTER_INIT else: underlying
                prefix.toString + str.DEFAULT_GETTER + (info.num + 1)

            # TODO: Reduce code duplication with UniqueExtMethName
            override def unmangle(name: SimpleName): TermName =
                i = skipSeparatorAndNum(name, str.DEFAULT_GETTER)
                if (i > 0):
                    index = name.drop(i).toString.toInt - 1
                    var original := name.take(i - str.DEFAULT_GETTER.length).asTermName
                    if (original == nme.DEFAULT_GETTER_INIT): original := nme.CONSTRUCTOR
                    apply(original, index)
                else: name

    val OuterSelectName: NumberedNameKind =
        """ Names of the form N_<outer>. Emitted by inliner, replaced by outer path
            in ExplicitOuter.
        """
        new NumberedNameKind(OUTERSELECT, "OuterSelect"):
            def mkString(underlying: TermName, info: ThisInfo) =
                assert(underlying.isEmpty)
                s"{info.num}_<outer>"

    val SuperAccessorName: PrefixNameKind = new PrefixNameKind(SUPERACCESSOR, "super$")
    val InitializerName: PrefixNameKind = new PrefixNameKind(INITIALIZER, "initial$")
    val ProtectedAccessorName: PrefixNameKind = new PrefixNameKind(PROTECTEDACCESSOR, "protected$")
    val InlineAccessorName: PrefixNameKind = new PrefixNameKind(INLINEACCESSOR, "inline$")

    enum AvoidNameKind(tag: Int, prefix: String) extends PrefixNameKind(tag, prefix):
        """ See `ConstraintHandling#LevelAvoidMap`."""
        override def definesNewName = True
        case UpperBound extends AvoidNameKind(AVOIDUPPER, "(upper)")
        case LowerBound extends AvoidNameKind(AVOIDLOWER, "(lower)")
        case BothBounds extends AvoidNameKind(AVOIDBOTH, "(avoid)")

    val BodyRetainerName: SuffixNameKind = new SuffixNameKind(BODYRETAINER, "$retainedBody")
    # Built on a plain string to avoid using a tag byte and messing with TASTy,
    # since those methods are built before the pickler.
    val IndirectBodyRetainerSuffix: String = "$indirectRetainedBody"

    def indirectRetainerName(name: TermName): TermName =
        (name.toString + IndirectBodyRetainerSuffix).toTermName

    val FieldName: SuffixNameKind =
        new SuffixNameKind(FIELD, "$$local"):
            override def mkString(underlying: TermName, info: ThisInfo) = underlying.toString

    val ExplicitFieldName: SuffixNameKind = new SuffixNameKind(EXPLICITFIELD, "$field")
    val ExtMethName: SuffixNameKind = new SuffixNameKind(EXTMETH, "$extension")
    val ParamAccessorName: SuffixNameKind = new SuffixNameKind(PARAMACC, "$accessor")

    val ModuleClassName: SuffixNameKind =
        new SuffixNameKind(OBJECTCLASS, "$", optInfoString = "ModuleClass")

    val DirectMethName: SuffixNameKind = new SuffixNameKind(DIRECT, "$direct")

    val AdaptedClosureName: SuffixNameKind =
        new SuffixNameKind(ADAPTEDCLOSURE, "$adapted"):
            override def definesNewName = True

    val SyntheticSetterName: SuffixNameKind = new SuffixNameKind(SETTER, "_$eq")
    val LazyVarHandleName: SuffixNameKind = new SuffixNameKind(LAZYVALVARHANDLE, "$lzyHandle")
    val ReplAssignName: SuffixNameKind = new SuffixNameKind(REPL_ASSIGN, str.REPL_ASSIGN_SUFFIX)

    object SignedName extends NameKind(SIGNED):
        """ A name together with a signature. Used in Tasty trees."""
        case class SignedInfo(sig: Signature, target: TermName) extends Info:
            assert(sig `ne` Signature.NotAMethod)

            override def toString: String =
                targetStr = if target.isEmpty: "" else: s" @{target}"
                s"{infoString} {sig}{targetStr}"

            override def hashCode: Int = ((sig.hashCode * 31) + target.hashCode * 31) + kind.hashCode

        type ThisInfo = SignedInfo

        def apply(qual: TermName, sig: Signature, target: TermName): TermName =
            qual.derived(new SignedInfo(sig, target))

        def unapply(name: DerivedName): Option[(TermName, Signature, TermName)] =
            match name:
            case DerivedName(underlying, info: SignedInfo): Some((underlying, info.sig, info.target))
            case _: `None`

        def mkString(underlying: TermName, info: ThisInfo): String = s"{underlying}[with sig {info.sig}]"
        def infoString: String = "Signed"

    val Scala2MethodNameKinds: List[NameKind] =
        """ Possible name kinds of a method that comes from Scala2 pickling info.
            and that need to be unmangled. Note: Scala2 protected accessors and setters
            can be left mangled, so they are not included in this list.
        """
        List(DefaultGetterName, ExtMethName, UniqueExtMethName)

    def simpleNameKindOfTag: Array[ClassifiedNameKind] = simpleNameKinds
    def qualifiedNameKindOfTag: Array[QualifiedNameKind] = qualifiedNameKinds
    def numberedNameKindOfTag: Array[NumberedNameKind] = numberedNameKinds
    def uniqueNameKindOfSeparator: util.EqHashMap[TermName, UniqueNameKind] = uniqueNameKinds
