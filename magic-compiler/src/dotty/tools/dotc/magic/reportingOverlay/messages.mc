# package dotty.tools.dotc
# package magic
# package reportingOverlay
from .reporting import *
from .reporting.messages import ReferenceMsg, SyntaxMsg, TypeMismatchMsg
from .core import *
from .Names import *
from .typer.Typer import BindingPrec
from .Contexts import Context
from .ErrorMessageID import *
from .Symbols import Symbol
from .Decorators import i
from .printing.Formatting import delay, hl

object messages:
    val byID: Map[ErrorMessageID, Message => Message] =
        Map(local:
            (AmbiguousReferenceID, local:
                case (msg: reporting.messages.AmbiguousReference): new AmbiguousReference(msg)
            )
        , local:
            (DoesNotConformToSelfTypeCantBeInstantiatedID, local:
                case (msg: reporting.messages.DoesNotConformToSelfTypeCantBeInstantiated): new DoesNotConformToSelfTypeCantBeInstantiated(msg)
            )
        )

    class AmbiguousReference(original: reporting.messages.AmbiguousReference) extends ReferenceMsg(AmbiguousReferenceID)(using original.msgContext), NoDisambiguation:
        from .original import *
        open def msg(using Context) = original.msg

        open def explain(using Context) =
            precedent =
                if newPrec == prevPrec:
                    "two name bindings of equal precedence\n                      |were introduced in the same scope.".stripMargin
                else:
                    "a name binding of lower precedence\n                      |in an inner scope cannot shadow a binding with higher precedence in an outer scope.".stripMargin

            i"|The identifier {name} is ambiguous because {precedent}\n                |\n                |There are three precedence levels. At the highest precedence are\n                | - Definitions in an enclosing scope\n                | - Names introduced by import of a specific name\n                |At the middle precedence are\n                | - Inherited definitions\n                |At the lowest precedence are all other kinds of bindings:\n                | - Names introduced by wildcard import\n                | - Definitions from packages in other files\n                |Note:\n                | - When importing, you can avoid naming conflicts by renaming:\n                |   {hl("from")} ... import {name} as {name.show}Tick\n                |"

    class DoesNotConformToSelfTypeCantBeInstantiated(original: reporting.messages.DoesNotConformToSelfTypeCantBeInstantiated) extends TypeMismatchMsg(original.tp, original.selfType)(DoesNotConformToSelfTypeCantBeInstantiatedID)(using original.msgContext):
        open def msg(using Context) = original.msg + ".\nThe class should be declared `abstract`."

    class UnableToExtendNonOpenClass(pclazz: Symbol)(using Context) extends SyntaxMsg(UnableToExtendSealedClassID):
        # We re-use an existingErrID for now. Should be changed when we start to have Magic-specific ErrIDs.
        open def msg(using Context) =
            i"{pclazz} cannot be extended in a separate file unless it is declared `open`."

        open def explain(using Context) =
            "A class can only be extended in a different file as its declaration if it is declared\n              |`open`. This restriction may be lifted by enabling the language import `adhocExtensions`\n              |for the extending class, for instance like this:\n              |\n              |    from magic.language import adhocExtensions\n              |\n              |See the documentation of adhocExtensions for possible use cases.\n              "
