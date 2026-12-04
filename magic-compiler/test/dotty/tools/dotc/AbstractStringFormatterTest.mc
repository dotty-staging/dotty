# package dotty.tools
# package dotc
from .core import *
from .Contexts import *
from .Decorators import *
from .Denotations import *
from .Flags import *
from .Names import *
from .StdNames import *
from .SymDenotations import *
from .Symbols import *
from .Types import *
from .config.Printers import *
from .printing.Formatting import Show
from .org.junit import Test
from .org.junit.Assert import *

abstract class AbstractStringFormatterTest extends DottyTest:
    override open def initializeCtx(fc: FreshContext) =
        super.initializeCtx(fc.setSetting(fc.settings.color, "never"))

    def Foo = newSymbol(defn.RootClass, typeName("Foo"), EmptyFlags, TypeBounds.empty).typeRef
    def Err = newErrorSymbol(defn.RootClass, typeName("Err"), "".toMessage)

    def Big =
        (1 `to` 120).foldLeft(defn.StringType): (tp, i) =>
            RefinedType(tp, typeName("A" * 69 + i), TypeAlias(defn.IntType))

    def mkCstrd =
        names = List(typeName("Foo"), typeName("Bar"))
        infos = List(TypeBounds.upper(defn.IntType), TypeBounds.upper(defn.StringType))
        tl = PolyType(names)(_ => infos, _ => defn.AnyType)
        TypeComparer.addToConstraint(tl, Nil)
        tl.paramRefs

    def ckSub(obtained: String, snippet: String) = assert(obtained.contains(snippet))
    def check(expected: String, obtained: String) = assertEquals(expected, obtained)
