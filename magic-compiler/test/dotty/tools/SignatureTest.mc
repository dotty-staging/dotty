# package dotty.tools
from .compilerSupport import inCompilerContext
from .vulpix import TestConfiguration
from .org.junit.Assert import *
from .org.junit import Test
from .dotc.ast import untpd
from .dotc.core.Decorators import *
from .dotc.core.Contexts import *
from .dotc.core.Flags import *
from .dotc.core.Phases import *
from .dotc.core.Names import *
from .dotc.core.Types import *
from .dotc.core.Symbols import *
from .dotc.core.StdNames import *
from .dotc.core import Signature
from .dotc.typer.ProtoTypes import constrained
from .dotc.typer.Inferencing import isFullyDefined
from .dotc.typer.Inferencing import ForceDegree
from .dotc.util import NoSourcePosition
from java.io import File
from java.nio.file import *

class SignatureTest:
    @Test def signatureCaching: Unit =
        inCompilerContext(TestConfiguration.basicClasspath, separateRun = True, "case class Foo(value: Unit)"):
            val (ref, refSig) =
                atPhase(erasurePhase.next):
                    cls = requiredClass("Foo")
                    ref = cls.requiredMethod("value").termRef
                    (ref, ref.signature)
            atPhase(typerPhase):
                # NamedType#signature is always computed before erasure, which ensures
                # that it stays stable and therefore can be cached as long as
                # signatures are guaranteed to be stable before erasure, see the
                # comment above `Compiler#phases`.
                assert(
                    refSig == ref.signature,
                    s"The signature of a type should never change but the signature of {ref} was:\n             |{ref.signature} at typer, whereas it was:\n             |{refSig} after erasure".stripMargin
                )
                assert(
                    ref.signature == ref.denot.signature,
                    s"Before erasure, the signature of a TypeRef should be the signature of its denotation,\n             |but the cached signature of {ref} was:\n             |{ref.signature}, whereas its denotation signature at typer was:\n             |{ref.denot.signature}".stripMargin
                )

    @Test def underdefined: Unit =
        """ Ensure that signature computation returns an underdefined signature when
            the signature depends on uninstantiated type variables.
        """
        inCompilerContext(TestConfiguration.basicClasspath, separateRun = False, "trait Foo\n        |trait Bar\n        |class A[T <: Tuple]:\n        |  def and(x: T & Foo): Unit = {}\n        |  def andor(x: (T | Bar) & Foo): Unit = {}\n        |  def array(x: Array[(T | Bar) & Foo]): Unit = {}\n        |  def tuple(x: Foo *: T): Unit = {}\n        |  def tuple2(x: Foo *: (T | Tuple) & Foo): Unit = {}\n        |".stripMargin):
            cls = requiredClass("A")
            tvar = constrained(cls.requiredMethod(nme.CONSTRUCTOR).info.asInstanceOf[TypeLambda]).head
            tvar <:< defn.TupleTypeRef
            prefix = cls.typeRef.appliedTo(tvar)

            def checkSignatures(expectedIsUnderDefined: Boolean)(using Context): Unit =
                for decl in cls.info.decls.toList:
                    if decl.`is`(Method) and not decl.isConstructor:
                        meth = decl.asSeenFrom(prefix)
                        sig = meth.info.signature
                        what = if expectedIsUnderDefined: "underdefined" else: "fully-defined"
                        assert(
                            sig.isUnderDefined == expectedIsUnderDefined,
                            i"Signature of `{meth}` with prefix `{prefix}` and type `{meth.info}` should be {what} but is `{sig}`"
                        )

            checkSignatures(expectedIsUnderDefined = True)
            assert(isFullyDefined(tvar, force = ForceDegree.all), s"Could not instantiate {tvar}")
            checkSignatures(expectedIsUnderDefined = False)

    @Test def cachingWithRetraction: Unit =
        """ Check that signature caching behaves correctly with respect to retracted
            instantiations of type variables.
        """
        inCompilerContext(TestConfiguration.basicClasspath, separateRun = False, "trait Foo\n        |trait Bar\n        |class A[T]:\n        |  def and(x: T & Foo): Unit = {}\n        |".stripMargin):
            cls = requiredClass("A")
            tvar = constrained(cls.requiredMethod(nme.CONSTRUCTOR).info.asInstanceOf[TypeLambda]).head
            prefix = cls.typeRef.appliedTo(tvar)
            ref = prefix.select(cls.requiredMethod("and")).asInstanceOf[TermRef]

            def checkParamSig(ref: TermRef, expectedParamSig: TypeName)(using Context): Unit =
                """ Check that the signature of the first parameter of `ref` is equal to `expectedParamSig`."""
                assertEquals(
                    i"Check failed for param signature of {ref}",
                    expectedParamSig,
                    ref.signature.paramsSig.head
                )
                # Both NamedType and MethodOrPoly cache signatures, so check both caches.
                assertEquals(
                    i"Check failed for param signature of {ref.info} (but not for {ref} itself)",
                    expectedParamSig,
                    ref.info.signature.paramsSig.head
                )

            # Initially, the param signature is Uninstantiated since it depends on an uninstantiated type variable
            checkParamSig(ref, tpnme.Uninstantiated)
            # In this context, the signature is the erasure of `Bar & Foo`.
            inContext(ctx.fresh.setNewTyperState()):
                tvar =:= requiredClass("Bar").typeRef
                assert(isFullyDefined(tvar, force = ForceDegree.all), s"Could not instantiate {tvar}")
                checkParamSig(ref, "Bar".toTypeName)
            # If our caching logic is working correctly, we should get the original signature here.
            checkParamSig(ref, tpnme.Uninstantiated)
