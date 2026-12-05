# package dotty.tools.backend.jvm
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core import *
from .Contexts import *
from .Symbols import *
from .Phases import *
from .NameKinds import LazyBitMapName, LazyLocalName
from .dotty.tools.dotc.core.Names import TermName
from .dotty.tools.dotc.core.StdNames import nme
from .dotty.tools.dotc.core.Types import MethodType

object SymbolUtils:
    def traitSuperAccessorName(sym: Symbol)(using Context): String =
        nameString = sym.javaSimpleName
        if (sym.name == nme.TRAIT_CONSTRUCTOR): nameString else: nameString + "$"

    def makeStatifiedDefSymbol(origSym: TermSymbol, name: TermName)(using Context): TermSymbol =
        info =
            match origSym.info:
            case (mt: MethodType):
                MethodType(nme.SELF :: mt.paramNames, origSym.owner.typeRef :: mt.paramInfos, mt.resType)

        origSym.copy(name = name.toTermName, flags = Method | JavaStatic, info = info).asTerm

    witness object symExtensions extends AnyRef:
        extension (sym: Symbol):
            private def isStaticModuleField(using Context): Boolean =
                """ Fields of static modules will be static at backend

                    Note that lazy val encoding assumes bitmap fields are non-static.
                    See also `genPlainClass` in `BCodeSkelBuilder.scala`.

                    TODO: remove the special handing of `LazyBitMapName` once we swtich to
                          the new lazy val encoding: https://github.com/scala/scala3/issues/7140
                """
                sym.owner.isStaticModuleClass and sym.isField and not sym.name.`is`(LazyBitMapName)
                and not sym.name.`is`(LazyLocalName)

            def isStaticMember(using Context): Boolean =
                # guard against no symbol cause this code is executed to select which call type(static\dynamic) to use to call array.clone
                (sym is not NoSymbol) and (sym.`is`(JavaStatic) or sym.isScalaStatic or sym.isStaticModuleField)

            def isStaticModuleClass(using Context): Boolean =
                """True for module classes of modules that are top-level or owned only by objects. Module classes
                   for such objects will get a MODULE$ flag and a corresponding static initializer.
                """
                sym.`is`(Module) and:
                    # scalac uses atPickling here
                    # this would not work if modules are created after pickling
                    # for example by specialization
                    original = toDenot(sym).initial
                    validity = original.validFor
                    atPhase(validity.lastPhaseId)(toDenot(sym).isStatic)

            def originalLexicallyEnclosingClass(using Context): Symbol =
                # used to populate the EnclosingMethod attribute.
                # it is very tricky in presence of classes(and anonymous classes) defined inside supper calls.
                if (sym.exists):
                    validity = toDenot(sym).initial.validFor
                    atPhase(validity.lastPhaseId)(toDenot(sym).lexicallyEnclosingClass)
                else: NoSymbol

            def isTopLevelModuleClass(using Context): Boolean =
                """True for module classes of package level objects. The backend will generate a mirror class for
                   such objects.
                """
                sym.`is`(ModuleClass) and atPhase(flattenPhase)(toDenot(sym).owner.`is`(PackageClass))
