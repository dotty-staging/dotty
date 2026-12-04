# package dotty.tools
# package dotc.core
from .compilerSupport import inCompilerContext
from .vulpix import TestConfiguration
from .dotty.tools.dotc.core.Contexts import *, witness *
from .dotty.tools.dotc.core.Decorators import *, witness *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.ast.tpd import *
from .dotty.tools.dotc.typer.ProtoTypes import constrained
from .org.junit import Test
from .dotty.tools import DottyTest

class ConstraintsTest:
    @Test def mergeParamsTransitivity: Unit =
        inCompilerContext(TestConfiguration.basicClasspath, scalaSources = "trait A { def foo[S, T, R]: Any  }"):
            val List(s, t, r) =
                constrained(requiredClass("A").typeRef.select("foo".toTermName).info.asInstanceOf[TypeLambda])
            innerCtx = ctx.fresh.setExploreTyperState()
            inContext(innerCtx)(s <:< t)
            t <:< r
            ctx.typerState.mergeConstraintWith(innerCtx.typerState)
            assert(
                s `frozen_<:<` r,
                i"Merging constraints `?S <: ?T` and `?T <: ?R` should result in `?S <:< ?R`: {ctx.typerState.constraint}"
            )
    end mergeParamsTransitivity

    @Test def mergeBoundsTransitivity: Unit =
        inCompilerContext(TestConfiguration.basicClasspath, scalaSources = "trait A { def foo[S, T]: Any  }"):
            val List(s, t) =
                constrained(requiredClass("A").typeRef.select("foo".toTermName).info.asInstanceOf[TypeLambda])
            innerCtx = ctx.fresh.setExploreTyperState()
            inContext(innerCtx)(s <:< t)
            defn.IntType <:< s
            ctx.typerState.mergeConstraintWith(innerCtx.typerState)
            assert(
                defn.IntType `frozen_<:<` t,
                i"Merging constraints `?S <: ?T` and `Int <: ?S` should result in `Int <:< ?T`: {ctx.typerState.constraint}"
            )
    end mergeBoundsTransitivity

    @Test def validBoundsInit: Unit =
        inCompilerContext(TestConfiguration.basicClasspath, scalaSources = "trait A { def foo[S >: T <: T | Int, T <: String]: Any  }"):
            val List(s, t) =
                constrained(requiredClass("A").typeRef.select("foo".toTermName).info.asInstanceOf[TypeLambda])
            val TypeBounds(lo, hi) = (ctx.typerState.constraint.entry(t.origin): @unchecked)
            assert(lo =:= defn.NothingType, i"Unexpected lower bound {lo} for {t}: {ctx.typerState.constraint}")
            assert(hi =:= defn.StringType, i"Unexpected upper bound {hi} for {t}: {ctx.typerState.constraint}")  # used to be Any

    @Test def validBoundsUnify: Unit =
        inCompilerContext(TestConfiguration.basicClasspath, scalaSources = "trait A { def foo[S >: T <: T | Int, T <: String | Int]: Any  }"):
            val List(s, t) =
                constrained(requiredClass("A").typeRef.select("foo".toTermName).info.asInstanceOf[TypeLambda])
            s <:< t
            val TypeBounds(lo, hi) = (ctx.typerState.constraint.entry(t.origin): @unchecked)
            assert(lo =:= defn.NothingType, i"Unexpected lower bound {lo} for {t}: {ctx.typerState.constraint}")
            assert(
                hi =:= (defn.StringType | defn.IntType),
                i"Unexpected upper bound {hi} for {t}: {ctx.typerState.constraint}"
            )

    @Test def validBoundsReplace: Unit =
        inCompilerContext(TestConfiguration.basicClasspath, scalaSources = "trait X; trait A { def foo[S <: U | X, T, U]: Any }"):
            val List(s, t, u) as tvars =
                constrained(requiredClass("A").typeRef.select("foo".toTermName).info.asInstanceOf[TypeLambda])
            s =:= t
            t =:= u
            for tvar in tvars:
                entry = ctx.typerState.constraint.entry(tvar.origin)
                assert(
                    not ctx.typerState.constraint.occursAtToplevel(tvar.origin, entry),
                    i"cyclic bound for {tvar.origin}: {entry} in {ctx.typerState.constraint}"
                )
