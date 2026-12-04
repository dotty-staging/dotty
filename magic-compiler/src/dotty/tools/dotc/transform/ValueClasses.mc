# package dotty.tools.dotc
# package transform
from .core import *
from .Types import *
from .Symbols import *
from .Contexts import *
from .Phases import *
from .Flags import *
from .StdNames import *

object ValueClasses:
    """ Methods that apply to user-defined value classes"""
    def isMethodWithExtension(sym: Symbol)(using Context): Boolean =
        d = sym.denot.initial
        d.validFor.firstPhaseId <= extensionMethodsPhase.id and d.isRealMethod and isDerivedValueClass(d.owner) and not d.isConstructor and not d.symbol.isSuperAccessor and not d.isInlineMethod
        and not d.`is`(Macro)

    def valueClassUnbox(cls: ClassSymbol)(using Context): Symbol =
        """ The member of a derived value class that unboxes it."""
        # (info.decl(nme.unbox)).orElse(...)      uncomment once we accept unbox methods
        cls.classInfo.decls.find(_.`is`(ParamAccessor))

    def u2evt(cls: ClassSymbol)(using Context): Symbol =
        """ For a value class `d`, this returns the synthetic cast from the underlying type to
            ErasedValueType defined in the companion module. This method is added to the module
            and further described in [[ExtensionMethods]].
        """
        cls.linkedClass.info.decl(nme.U2EVT).symbol

    def evt2u(cls: ClassSymbol)(using Context): Symbol =
        """ For a value class `d`, this returns the synthetic cast from ErasedValueType to the
            underlying type defined in the companion module. This method is added to the module
            and further described in [[ExtensionMethods]].
        """
        cls.linkedClass.info.decl(nme.EVT2U).symbol

    def underlyingOfValueClass(sym: ClassSymbol)(using Context): Type =
        """ The unboxed type that underlies a derived value class"""
        valueClassUnbox(sym).info.resultType
