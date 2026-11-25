# package dotty.tools.dotc
# package magic
# package reportingOverlay
from reporting import *
from core import *
from Names import *
from typer.Typer import BindingPrec
from Contexts import Context
from ErrorMessageID import *
from Decorators import i
from printing.Formatting import delay, hl

object messages:
    val byID: Map[ErrorMessageID, Message => Message] =
        Map:
            (AmbiguousReferenceID, {{<{ case msg: reporting.AmbiguousReference => new AmbiguousReference(msg) }>}})

    class AmbiguousReference(original: reporting.AmbiguousReference) extends ReferenceMsg(AmbiguousReferenceID)(using original.msgContext), NoDisambiguation:
        from original import *
        def msg(using Context) = original.msg

        def explain(using Context) =
            precedent =
                if newPrec == prevPrec:
                    "two name bindings of equal precedence\n                      |were introduced in the same scope.".stripMargin
                else:
                    "a name binding of lower precedence\n                      |in an inner scope cannot shadow a binding with higher precedence in an outer scope.".stripMargin

            i"|The identifier {name} is ambiguous because {precedent}\n                |\n                |There are two precedences. At the higher precedence are\n                | - Definitions in an enclosing scope\n                | - Names introduced by import of a specific name\n                |At the lower predendece are all other kinds of bindings:\n                | - Inherited definitions\n                | - Names introduced by wildcard import\n                | - Definitions from packages in other files\n                |Note:\n                | - When importing, you can avoid naming conflicts by renaming:\n                |   {hl("from")} ... import {name} as {name.show}Tick\n                |"
