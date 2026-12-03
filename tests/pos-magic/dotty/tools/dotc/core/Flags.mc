# package dotty.tools.dotc
# package core
object Flags:
    object opaques:
        opaque type FlagSet = Long
        """ A FlagSet represents a set of flags. Flags are encoded as follows:
            The first two bits indicate whether a flag set applies to terms,
            to types, or to both.  Bits 2..63 are available for properties
            and can be doubly used for terms and types.
        """

        def FlagSet(bits: Long): FlagSet = bits
        def toBits(fs: FlagSet): Long = fs

        opaque type Flag <: FlagSet = Long
        """ A flag set consisting of a single flag"""

        private[Flags] def Flag(bits: Long): Flag = bits

    from opaques export FlagSet
    type Flag = opaques.Flag

    extension (x: FlagSet):
        inline def bits: Long = opaques.toBits(x)

        def |(y: FlagSet): FlagSet =
            """ The union of the given flag sets.
                Combining two FlagSets with `|` will give a FlagSet
                that has the intersection of the applicability to terms/types
                of the two flag sets. It is checked that the intersection is not empty.
            """
            if (x.bits == 0): y
            else if (y.bits == 0): x
            else:
                tbits = x.bits & y.bits & KINDFLAGS
                if (tbits == 0): assert(False, s"illegal flagset combination: {x.flagsString} and {y.flagsString}")
                FlagSet(tbits | ((x.bits | y.bits) & ~KINDFLAGS))

        def &(y: FlagSet): FlagSet = FlagSet(x.bits & y.bits)
        """ The intersection of the given flag sets"""

        def &~(y: FlagSet): FlagSet =
            """ The intersection of a flag set with the complement of another flag set"""
            tbits = x.bits & KINDFLAGS
            if ((tbits & y.bits) == 0): x else: FlagSet(tbits | ((x.bits & ~y.bits) & ~KINDFLAGS))

        def ^(y: FlagSet) = FlagSet((x.bits | y.bits) & KINDFLAGS | (x.bits ^ y.bits) & ~KINDFLAGS)

        def `is`(flag: Flag): Boolean =
            """ Does the given flag set contain the given flag?
                This means that both the kind flags and the carrier bits have non-empty intersection.
            """
            fs = x.bits & flag.bits
            (fs & KINDFLAGS) != 0 and (fs & ~KINDFLAGS) != 0

        def `is`(flag: Flag, butNot: FlagSet): Boolean = x.`is`(flag) and not x.isOneOf(butNot)
        """ Does the given flag set contain the given flag
            and at the same time contain none of the flags in the `butNot` set?
        """

        def isOneOf(flags: FlagSet): Boolean =
            """ Does the given flag set have a non-empty intersection with another flag set?
                This means that both the kind flags and the carrier bits have non-empty intersection.
            """
            fs = x.bits & flags.bits
            (fs & KINDFLAGS) != 0 and (fs & ~KINDFLAGS) != 0

        def isOneOf(flags: FlagSet, butNot: FlagSet): Boolean = x.isOneOf(flags) and not x.isOneOf(butNot)
        """ Does the given flag set have a non-empty intersection with another flag set,
            and at the same time contain none of the flags in the `butNot` set?
        """

        def isAllOf(flags: FlagSet): Boolean =
            """ Does a given flag set have all of the flags of another flag set?
                Pre: The intersection of the term/type flags of both sets must be non-empty.
            """
            fs = x.bits & flags.bits
            ((fs & KINDFLAGS) != 0 or flags.bits == 0) and (fs >>> TYPESHIFT) == (flags.bits >>> TYPESHIFT)

        def isAllOf(flags: FlagSet, butNot: FlagSet): Boolean = x.isAllOf(flags) and not x.isOneOf(butNot)
        """ Does a given flag set have all of the flags in another flag set
            and at the same time contain none of the flags in the `butNot` set?
            Pre: The intersection of the term/type flags of both sets must be non-empty.
        """

        def isEmpty: Boolean = (x.bits & ~KINDFLAGS) == 0

        def <=(y: FlagSet): Boolean = (x.bits & y.bits) == x.bits
        """ Is a given flag set a subset of another flag set?"""

        def isTermFlags: Boolean = (x.bits & TERMS) != 0
        """ Does the given flag set apply to terms?"""

        def isTypeFlags: Boolean = (x.bits & TYPES) != 0
        """ Does the given flag set apply to terms?"""

        def toTypeFlags: FlagSet = if (x.bits == 0): x else: FlagSet(x.bits & ~KINDFLAGS | TYPES)
        """ The given flag set with all flags transposed to be type flags"""

        def toTermFlags: FlagSet = if (x.bits == 0): x else: FlagSet(x.bits & ~KINDFLAGS | TERMS)
        """ The given flag set with all flags transposed to be term flags"""

        def toCommonFlags: FlagSet = if (x.bits == 0): x else: FlagSet(x.bits | KINDFLAGS)
        """ The given flag set with all flags transposed to be common flags"""

        def numFlags: Int = java.lang.Long.bitCount(x.bits & ~KINDFLAGS)
        """ The number of non-kind flags in the given flag set"""

        def firstBit: Int = java.lang.Long.numberOfTrailingZeros(x.bits & ~KINDFLAGS)
        """ The lowest non-kind bit set in the given flag set"""

        private def flagString(idx: Int): List[String] =
            """ The  list of non-empty names of flags with given index idx that are set in the given flag set"""
            if ((x.bits & ((1: Long) << idx)) == 0): Nil
            else:
                def halfString(kind: Int) = if ((x.bits & ((1: Long) << kind)) != 0): flagName(idx)(kind) else: ""
                termFS = halfString(TERMindex)
                typeFS = halfString(TYPEindex)
                strs = termFS :: (if (termFS == typeFS): Nil else: typeFS :: Nil)
                strs `filter` (_.nonEmpty)

        def flagStrings(privateWithin: String = ""): Seq[String] =
            """ The list of non-empty names of flags that are set in the given flag set"""
            var rawStrings := (2 `to` MaxFlag).flatMap(x.flagString(_))  # DOTTY problem: cannot drop with (_)
            if (not privateWithin.isEmpty and not x.`is`(Protected)): rawStrings :+= "private"
            scopeStr = if (x.`is`(Local)): "this" else: privateWithin
            if (scopeStr != ""):
                rawStrings.filter(_ != "<local>").map:
                    case "private": s"private[{scopeStr}]"
                    case "protected": s"protected[{scopeStr}]"
                    case str: str
            else: rawStrings

        def flagsString: String = x.flagStrings("").mkString(" ")
        """ The string representation of the given flag set"""

    # Temporary while extension names are in flux
    def `or`(x1: FlagSet, x2: FlagSet) = x1 | x2
    def `and`(x1: FlagSet, x2: FlagSet) = x1 & x2
    def termFlagSet(x: Long) = FlagSet(TERMS | x)
    private inline val TYPESHIFT = 2
    private inline val TERMindex = 0
    private inline val TYPEindex = 1
    private inline val TERMS = 1 << TERMindex
    private inline val TYPES = 1 << TYPEindex
    private inline val KINDFLAGS = TERMS | TYPES
    private inline val FirstFlag = 2
    private inline val FirstNotPickledFlag = 48
    private inline val MaxFlag = 63
    private val flagName = Array.fill(64, 2)("")
    private def isDefinedAsFlag(idx: Int) = flagName(idx).exists(_.nonEmpty)

    private def flagRange(start: Int, end: Int) =
        """ The flag set containing all defined flags of either kind whose bits
            lie in the given range
        """
        FlagSet:
            (start `until` end).foldLeft(KINDFLAGS.toLong): (bits, idx) =>
                if (isDefinedAsFlag(idx)): bits | ((1: Long) << idx) else: bits

    def union(flagss: *FlagSet): FlagSet =
        """ The union of all flags in given flag set"""
        var flag := EmptyFlags
        for f in flagss: flag |= f
        flag

    def commonFlags(flagss: *FlagSet): FlagSet = union(*flagss.map(_.toCommonFlags))

    val EmptyFlags: FlagSet = FlagSet(0)
    """ The empty flag set"""

    val UndefinedFlags: FlagSet = FlagSet(~KINDFLAGS)
    """ The undefined flag set"""

    private def newFlags(index: Int, name: String, typeName: String = ""): (Flag, Flag, Flag) =
        """ Three flags with given index between 2 and 63.
            The first applies to both terms and types. the second is a term flag, and
            the third is a type flag. Installs given name(s) as the name(s) of the flags.
            @param name     The name to be used for the term flag
            @param typeName The name to be used for the type flag, if it is different from `name`.
        """
        flagName(index)(TERMindex) := name
        flagName(index)(TYPEindex) := if (typeName.isEmpty): name else: typeName
        bits = (1: Long) << index
        (opaques.Flag(KINDFLAGS | bits), opaques.Flag(TERMS | bits), opaques.Flag(TYPES | bits))

    # ----------------- Available flags -----------------------------------------------------

    #[* Labeled with `private` modifier ]#
    val (_ as Private, _ as PrivateTerm, _ as PrivateType) = newFlags(2, "private")
    #[* Labeled with `protected` modifier ]#
    val (_ as Protected, _, _) = newFlags(3, "protected")
    #[* Labeled with `override` modifier ]#
    val (_ as Override, _, _) = newFlags(4, "override")
    #[* A declared, but not defined member ]#
    val (_ as Deferred, _ as DeferredTerm, _ as DeferredType) = newFlags(5, "<deferred>")
    #[* Labeled with `final` modifier ]#
    val (_ as Final, _, _) = newFlags(6, "final")
    #[* A method symbol ]#
    val (_, _ as Method, _) = newFlags(7, "<method>")
    #[* A (term or type) parameter to a class or method ]#
    val (_ as Param, _ as TermParam, _ as TypeParam) = newFlags(8, "<param>")
    #[* Labeled with `implicit` modifier (implicit value) ]#
    val (_ as Implicit, _ as ImplicitVal, _) = newFlags(9, "implicit")
    # In the Magic parser, we re-use the Implicit flag to indicate a consume modifier.
    # In the Scala parser, consume is represented as an annotation.
    val MagicConsume = Implicit
    #[* Labeled with `lazy` (a lazy val) / a trait ]#
    val (_ as LazyOrTrait, _ as Lazy, _ as Trait) = newFlags(10, "lazy", "<trait>")
    #[* A value or variable accessor (getter or setter) ]#
    val (_ as AccessorOrSealed, _ as Accessor, _ as Sealed) = newFlags(11, "<accessor>", "sealed")
    #[* A mutable var ]#
    val (_, _ as Mutable, _) = newFlags(12, "mutable")
    #[* Symbol is local to current class (i.e. private[this] or protected[this]
     *  pre: Private or Protected are also set
    ]#
    val (_ as Local, _, _) = newFlags(13, "<local>")
    #[* A field generated for a primary constructor parameter (no matter if it's a 'val' or not),
     *  or an accessor of such a field / An `into` modifier on a class
    ]#
    val (_ as ParamAccessorOrInto, _ as ParamAccessor, _ as Into) =
        newFlags(14, "<paramaccessor>", "into")
    #[* A value or class implementing a module ]#
    val (_ as Module, _ as ModuleVal, _ as ModuleClass) = newFlags(15, "module")
    #[* A value or class representing a package ]#
    val (_ as Package, _ as PackageVal, _ as PackageClass) = newFlags(16, "<package>")
    #[* A case class or its companion object
     *  Note: Case is also used to indicate that a symbol is bound by a pattern.
    ]#
    val (_ as Case, _ as CaseVal, _ as CaseClass) = newFlags(17, "case")
    #[* A compiler-generated symbol, which is visible for type-checking
     *  (compare with artifact)
    ]#
    val (_ as Synthetic, _, _) = newFlags(18, "<synthetic>")
    #[* Labelled with `inline` modifier ]#
    val (_ as Inline, _, _) = newFlags(19, "inline")
    #[* An outer accessor / a covariant type variable ]#
    val (_ as OuterOrCovariant, _ as OuterAccessor, _ as Covariant) =
        newFlags(20, "<outer accessor>", "<covariant>")
    #[* The label of a labeled block / a contravariant type variable ]#
    val (_ as LabelOrContravariant, _ as Label, _ as Contravariant) =
        newFlags(21, "<label>", "<contravariant>")
    #[* Labeled with of abstract & override
     *    /
     *  A trait that has only abstract methods as members
     *  and therefore can be represented by a Java interface.
     *  Warning: PureInterface is set during regular typer pass, should be tested only after typer.
    ]#
    val (_, _ as AbsOverride, _ as PureInterface) = newFlags(22, "abstract override", "interface")
    #[* Labeled with `abstract` modifier (an abstract class)
     *  Note: You should never see Abstract on any symbol except a class.
     *  Note: the flag counts as common, because it can be combined with OVERRIDE in a term.
    ]#
    val (_ as Abstract, _, _) = newFlags(23, "abstract")
    #[* Lazy val or method is known or assumed to be stable and realizable.
     *
     *  For a trait constructor, this is set if and only if owner.is(NoInits),
     *  including for Java interfaces and for Scala 2 traits. It will be used by
     *
     *  - the purity analysis used by the inliner to decide whether it is safe to elide, and
     *  - the TASTy reader of Scala 2.13, to determine whether there is a $init$ method.
     *
     *  StableRealizable is
     *  - asserted for methods
     *  - automatic in conjunction with Module or Enum vals
     *  - cached for other vals
    ]#
    val (_, _ as StableRealizable, _ as Magic) = newFlags(24, "<stable> / <magic>")
    #[* A case parameter accessor / an unpickled Scala 2 TASTy (only for Scala 2 stdlib) ]#
    val (_, _ as CaseAccessor, _ as Scala2Tasty) = newFlags(25, "<caseaccessor>", "<scala-2-tasty>")
    #[* A Scala 2x super accessor / an unpickled Scala 2.x class ]#
    val (_ as SuperParamAliasOrScala2x, _ as SuperParamAlias, _ as Scala2x) =
        newFlags(26, "<super-param-alias>", "<scala-2.x>")
    #[* A parameter with a default value / an impure untpd.FunctionWithMods type ]#
    val (_, _ as HasDefault, _ as Impure) = newFlags(27, "<hasdefault>", "<impure>")
    #[* An extension method, or a collective extension instance ]#
    val (_ as Extension, _ as ExtensionMethod, _) = newFlags(28, "<extension>")
    #[* An inferable (`given`) parameter ]#
    val (_ as Given, _ as GivenVal, _) = newFlags(29, "given")
    #[* Symbol is defined by a Java class ]#
    val (_ as JavaDefined, _ as JavaDefinedVal, _) = newFlags(30, "<java>")
    #[* Symbol is implemented as a Java static ]#
    val (_ as JavaStatic, _ as JavaStaticTerm, _ as JavaStaticType) = newFlags(31, "<static>")
    #[* Variable is accessed from nested function
     *    /
     *  Trait does not have own fields or initialization code or class does not
     *  have own or inherited initialization code.
     *
     *  Warning: NoInits is set during regular typer pass, should be tested only after typer.
    ]#
    val (_, _ as Captured, _ as NoInits) = newFlags(32, "<captured>", "<noinits>")
    #[* Symbol should be ignored when typechecking; will be marked ACC_SYNTHETIC in bytecode ]#
    val (_ as Artifact, _, _) = newFlags(33, "<artifact>")
    #[* A bridge method. Set by Erasure ]#
    val (_, _ as Bridge, _) = newFlags(34, "<bridge>")
    #[* A proxy for an argument to an inline method ]#
    val (_, _ as InlineProxy, _) = newFlags(35, "<inline proxy>")
    #[* Symbol is a method which should be marked ACC_SYNCHRONIZED ]#
    val (_, _ as Synchronized, _) = newFlags(36, "<synchronized>")
    #[* Symbol is a Java-style varargs method / a Java annotation ]#
    val (_, _ as JavaVarargs, _ as JavaAnnotation) = newFlags(37, "<varargs>", "<java-annotation>")
    #[* Symbol is a Java default method ]#
    val (_, _ as DefaultMethod, _) = newFlags(38, "<defaultmethod>")
    #[* Symbol is a transparent inline method or trait ]#
    val (_ as Transparent, _, _ as TransparentType) = newFlags(39, "transparent")
    #[* Symbol is an enum class or enum case (if used with case) ]#
    val (_ as Enum, _ as EnumVal, _) = newFlags(40, "enum")
    #[* An export forwarder ]#
    val (_ as Exported, _ as ExportedTerm, _ as ExportedType) = newFlags(41, "exported")
    #[* Labeled with `erased` modifier (erased value or class)  ]#
    val (_ as Erased, _, _) = newFlags(42, "erased")
    #[* An opaque type alias or a class containing one ]#
    val (_ as Opaque, _, _) = newFlags(43, "opaque")
    #[* An infix method or type ]#
    val (_ as Infix, _, _) = newFlags(44, "infix")
    #[* Symbol cannot be found as a member during typer ]#
    val (_ as Invisible, _, _) = newFlags(45, "<invisible>")
    #[* Tracked modifier for class parameter / a class with some tracked parameters ]#
    val (_ as Tracked, _, _ as Dependent) = newFlags(46, "tracked")
    #[* Open modifier ]#
    val (_ as Open, _, _) = newFlags(47, "open")
    # ------------ Flags following this one are not pickled ----------------------------------

    #[* Symbol is not a member of its owner ]#
    val (_ as NonMember, _, _) = newFlags(49, "<non-member>")
    #[* Denotation is in train of being loaded and completed, used to catch cyclic dependencies ]#
    val (_ as Touched, _, _) = newFlags(50, "<touched>")
    #[* Class has been lifted out to package level, local value has been lifted out to class level ]#
    val (_ as Lifted, _, _) = newFlags(51, "<lifted>")  # only used from lambda-lift (could be merged with ConstructorProxy)
    #[* Term member has been mixed in ]#
    val (_ as MixedIn, _, _) = newFlags(52, "<mixedin>")
    #[* Symbol is a generated specialized member ]#
    val (_ as Specialized, _, _) = newFlags(53, "<specialized>")
    #[* Symbol is a self name ]#
    val (_, _ as SelfName, _) = newFlags(54, "<selfname>")
    #[* A Scala 2 superaccessor (only needed during Scala2Unpickling) /
     *  an existentially bound symbol (Scala 2.x only) ]#
    val (_ as Scala2SpecialFlags, _ as Scala2SuperAccessor, _ as Scala2Existential) =
        newFlags(55, "<existential>")
    #[* Children were queried on this class ]#
    val (_, _, _ as ChildrenQueried) = newFlags(56, "<children-queried>")
    #[* A module variable (Scala 2.x only) / a capture-checked class
     *  (Scala2ModuleVar is re-used as a flag for private parameter accessors in Recheck)
    ]#
    val (_, _ as Scala2ModuleVar, _ as CaptureChecked) = newFlags(57, "<modulevar>/<cc>")
    #[* A macro ]#
    val (_ as Macro, _, _) = newFlags(58, "<macro>")
    #[* Translation of Scala2's EXPANDEDNAME flag. This flag is never stored in
     *  symbols, is only used locally when reading the flags of a Scala2 symbol.
     *  It's therefore safe to share the code with `HasDefaultParams` because
     *  the latter is never present in Scala2 unpickle info.
     *    /
     *  A method that is known to have (defined or inherited) default parameters
    ]#
    val (_ as Scala2ExpandedName, _ as HasDefaultParams, _) = newFlags(59, "<has-default-params>")
    #[* A method that is known to have no default parameters
     *    /
     *  A type symbol with provisional empty bounds
    ]#
    val (_, _ as NoDefaultParams, _ as Provisional) =
        newFlags(60, "<no-default-params>", "<provisional>")
    #[* A denotation that is valid in all run-ids ]#
    val (_ as Permanent, _, _) = newFlags(61, "<permanent>")
    #[* A phantom symbol made up by the compiler to achieve special typing rules.
     *  Phantom symbols cannot be used as regular values, and will be erased after erasure phase.
     *  - For constructor proxies (companion or apply method).
     *  - For dummy capture parameters in capture sets (variables or fields).
    ]#
    val (_ as PhantomSymbol, _, _) = newFlags(62, "<phantom symbol>")  # (could be merged with Lifted)

    # --------- Combined Flag Sets and Conjunctions ----------------------

    val AnyFlags: FlagSet = flagRange(FirstFlag, MaxFlag)
    """ All possible flags"""

    val PickledFlags: FlagSet = flagRange(FirstFlag, FirstNotPickledFlag)
    """ These flags are pickled"""

    val AccessFlags: FlagSet = Local | Private | Protected
    """ Flags representing access rights"""

    private val CommonSourceModifierFlags: FlagSet =
        """ Flags representing source modifiers"""
        commonFlags(
            Private,
            Protected,
            Final,
            Case,
            Implicit,
            Given,
            Override,
            JavaStatic,
            Transparent,
            Erased,
            Synchronized,
            Inline
        )

    val TypeSourceModifierFlags: FlagSet =
        CommonSourceModifierFlags.toTypeFlags | Abstract | Sealed | Opaque | Open | Into

    val TermSourceModifierFlags: FlagSet =
        CommonSourceModifierFlags.toTermFlags | AbsOverride | Lazy | Tracked

    val ModifierFlags: FlagSet =
        """ Flags representing modifiers that can appear in trees"""
        TypeSourceModifierFlags.toCommonFlags | TermSourceModifierFlags.toCommonFlags | commonFlags(Module, Param, Synthetic, Package, Local, Mutable, Trait)

    val MagicClsParamModifierFlags: FlagSet = MagicDefParamModifierFlags | Private | Override | Open
    """ Flag sets needed in the Magic parser"""

    val MagicDefParamModifierFlags: FlagSet = commonFlags(Inline, Erased, MagicConsume)

    val MagicLocalModifierFlags: FlagSet =
        commonFlags(
            Abstract,
            Case,
            Sealed,
            Open,
            Given,
            Inline,
            Transparent,
            Lazy,
            Into,
            Erased,
            Mutable,
            MagicConsume
        )

    val MagicModifierFlags: FlagSet = MagicLocalModifierFlags | commonFlags(Private, Opaque, Override)

    val FromStartFlags: FlagSet =
        """ Flags that are not (re)set when completing the denotation
            TODO: Should check that FromStartFlags do not change in completion
        """
        commonFlags(
            Module,
            Package,
            Deferred,
            Method,
            Case,
            Enum,
            Param,
            ParamAccessorOrInto,
            Scala2SpecialFlags,
            Mutable,
            Open,
            Opaque,
            Touched,
            JavaStatic,
            OuterOrCovariant,
            LabelOrContravariant,
            CaseAccessor,
            Tracked,
            Extension,
            NonMember,
            Implicit,
            Given,
            Permanent,
            Synthetic,
            Exported,
            SuperParamAliasOrScala2x,
            Inline,
            Macro,
            PhantomSymbol,
            Invisible
        )

    val AfterLoadFlags: FlagSet =
        """ Flags that are not (re)set when completing the denotation, or, if symbol is
            a top-level class or object, when completing the denotation once the class
            file defining the symbol is loaded (which is generally before the denotation
            is completed)
        """
        commonFlags(
            FromStartFlags,
            AccessFlags,
            Final,
            AccessorOrSealed,
            Abstract,
            LazyOrTrait,
            SelfName,
            JavaDefined,
            JavaAnnotation,
            Transparent,
            CaptureChecked,
            Magic
        )

    val UnstableValueFlags: FlagSet = Mutable | Method
    """ A value that's unstable unless complemented with a Stable flag"""

    val VarianceFlags: FlagSet = Covariant | Contravariant
    """ Flags that express the variance of a type parameter."""

    # ----- Creation flag sets ----------------------------------

    val ModuleValCreationFlags: FlagSet = ModuleVal | Lazy | Final | StableRealizable
    """ Modules always have these flags set"""

    val ModuleClassCreationFlags: FlagSet = ModuleClass | Final
    """ Module classes always have these flags set"""

    val AccessorCreationFlags: FlagSet = Method | Accessor
    """ Accessors always have these flags set"""

    val PureInterfaceCreationFlags: FlagSet = Trait | NoInits | PureInterface
    """ Pure interfaces always have these flags"""

    val SelfSymFlags: FlagSet = Private | Local | Deferred
    """ The flags of the self symbol"""

    val ClassTypeParamCreationFlags: FlagSet =
        """ The flags of a class type parameter"""
        TypeParam | Deferred | Private | Local

    val PackageCreationFlags: FlagSet =
        """ Packages and package classes always have these flags set"""
        Module | Package | Final | JavaDefined

    # ----- Retained flag sets ----------------------------------

    val RetainedTypeArgFlags: FlagSet = VarianceFlags | Protected | Local
    """ Flags that are passed from a type parameter of a class to a refinement symbol
       that sets the type parameter
    """

    val RetainedModuleValAndClassFlags: FlagSet =
        """ Flags that can apply to both a module val and a module class, except those that
            are added at creation anyway
        """
        AccessFlags | Package | Case | Synthetic | JavaDefined | JavaStatic | Artifact | Lifted | MixedIn | Specialized | PhantomSymbol | Invisible

    val RetainedModuleValFlags: FlagSet =
        """ Flags that can apply to a module val"""
        RetainedModuleValAndClassFlags | Override | Final | Method | Implicit | Given | Lazy | Erased | Accessor | AbsOverride | StableRealizable | Captured | Synchronized | Transparent

    val RetainedModuleClassFlags: FlagSet = RetainedModuleValAndClassFlags | Enum
    """ Flags that can apply to a module class"""

    val RetainedExportTermFlags =
        Infix | Given | Implicit | Inline | Transparent | HasDefaultParams | NoDefaultParams | ExtensionMethod
    """ Flags retained in term export forwarders"""

    val RetainedExportTermParamFlags = Given | Implicit | Erased | HasDefault | Inline
    """ Flags retained in parameters of term export forwarders"""

    val MandatoryExportTermFlags = Exported | Method | Final

    val RetainedExportTypeFlags = Infix
    """ Flags retained in type export forwarders"""

    val ClassOnlyFlags = Sealed | Open | Abstract.toTypeFlags
    """ Flags that apply only to classes"""

    # ------- Other flag sets -------------------------------------

    val NotConcrete: FlagSet = AbsOverride | Deferred
    val AbstractFinal: FlagSet = Abstract | Final
    val AbstractOverride: FlagSet = Abstract | Override
    val AbstractSealed: FlagSet = Abstract | Sealed
    val AbstractOrTrait: FlagSet = Abstract | Trait
    val EffectivelyOpenFlags = Abstract | JavaDefined | Open | Scala2x | Trait
    val AccessorOrDeferred: FlagSet = Accessor | Deferred
    val PrivateAccessor: FlagSet = Accessor | Private
    val AccessorOrSynthetic: FlagSet = Accessor | Synthetic
    val JavaOrPrivateOrSynthetic: FlagSet = Artifact | JavaDefined | Private | Synthetic
    val PrivateOrSynthetic: FlagSet = Artifact | Private | Synthetic
    val EnumCase: FlagSet = Case | Enum
    val CovariantLocal: FlagSet = Covariant | Local  # A covariant type parameter
    val ContravariantLocal: FlagSet = Contravariant | Local  # A contravariant type parameter
    val ConstructorProxyModule: FlagSet = PhantomSymbol | Module
    val CaptureParam: FlagSet = PhantomSymbol | StableRealizable | Synthetic
    val DefaultParameter: FlagSet = HasDefault | Param  # A Scala 2x default parameter
    val DeferredInline: FlagSet = Deferred | Inline
    val DeferredMethod: FlagSet = Deferred | Method
    val DeferredOrLazy: FlagSet = Deferred | Lazy
    val DeferredOrLazyOrMethod: FlagSet = Deferred | Lazy | Method
    val DeferredOrOpen: FlagSet = Deferred | Open
    val DeferredOrTermParamOrAccessor: FlagSet = Deferred | ParamAccessor | TermParam  # term symbols without right-hand sides
    val DeferredOrTypeParam: FlagSet = Deferred | TypeParam  # type symbols without right-hand sides
    val DeferredGivenFlags: FlagSet = Deferred | Given | HasDefault
    val EnumValue: FlagSet = Enum | StableRealizable  # A Scala enum value
    val FinalOrInline: FlagSet = Final | Inline
    val FinalOrModuleClass: FlagSet = Final | ModuleClass  # A module class or a final class
    val EffectivelyFinalFlags: FlagSet = Final | Private

    val ExcludedForwarder: Flags.FlagSet =
        Specialized | Lifted | Protected | JavaStatic | Private | Macro | PhantomSymbol

    val FinalOrSealed: FlagSet = Final | Sealed
    val GivenOrImplicit: FlagSet = Given | Implicit
    val GivenOrImplicitVal: FlagSet = GivenOrImplicit.toTermFlags
    val GivenMethod: FlagSet = Given | Method
    val LazyGiven: FlagSet = Given | Lazy
    val InlineOrProxy: FlagSet = Inline | InlineProxy  # An inline method or inline argument proxy */
    val InlineMethod: FlagSet = Inline | Method
    val InlineImplicitMethod: FlagSet = Implicit | InlineMethod
    val InlineTrait: FlagSet = Inline | Trait
    val InlineParam: FlagSet = Inline | Param
    val InlineByNameProxy: FlagSet = InlineProxy | Method
    val JavaEnum: FlagSet = JavaDefined | Enum  # A Java enum trait
    val JavaEnumValue: FlagSet = JavaDefined | EnumValue  # A Java enum value
    val JavaModule: FlagSet = JavaDefined | Module  # A Java companion object
    val JavaInterface: FlagSet = JavaDefined | NoInits | Trait
    val JavaProtected: FlagSet = JavaDefined | Protected
    val MethodOrLazy: FlagSet = Lazy | Method
    val MethodOrLazyOrMutable: FlagSet = Lazy | Method | Mutable
    val LiftedMethod: FlagSet = Lifted | Method
    val LocalParam: FlagSet = Local | Param
    val LocalParamAccessor: FlagSet = Local | ParamAccessor | Private
    val PrivateLocal: FlagSet = Local | Private  # private[this]
    val ProtectedLocal: FlagSet = Local | Protected
    val MethodOrModule: FlagSet = Method | Module
    val ParamForwarder: FlagSet = Method | ParamAccessor | StableRealizable  # A parameter forwarder
    val PrivateMethod: FlagSet = Method | Private
    val StableMethod: FlagSet = Method | StableRealizable
    val NoInitsInterface: FlagSet = NoInits | PureInterface
    val NoInitsTrait: FlagSet = NoInits | Trait  # A trait that does not need to be initialized
    val ValidForeverFlags: FlagSet = Package | Permanent | Scala2SpecialFlags
    val TermParamOrAccessor: FlagSet = Param | ParamAccessor
    val PrivateParamAccessor: FlagSet = ParamAccessor | Private
    val PrivateOrArtifact: FlagSet = Private | Artifact
    val ClassTypeParam: FlagSet = Private | TypeParam
    val Scala2Trait: FlagSet = Scala2x | Trait
    val SyntheticArtifact: FlagSet = Synthetic | Artifact
    val SyntheticCase: FlagSet = Synthetic | Case
    val SyntheticMethod: FlagSet = Synthetic | Method
    val SyntheticModule: FlagSet = Synthetic | Module
    val SyntheticOpaque: FlagSet = Synthetic | Opaque
    val SyntheticParam: FlagSet = Synthetic | Param
    val SyntheticTermParam: FlagSet = Synthetic | TermParam
    val SyntheticTypeParam: FlagSet = Synthetic | TypeParam
