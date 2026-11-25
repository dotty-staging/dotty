package dotty.tools.dotc
package magic
package reportingOverlay

import reporting.*
import core.*
import Names.*
import typer.Typer.BindingPrec
import Contexts.Context
import ErrorMessageID.*
import Decorators.i
import printing.Formatting.{delay, hl}

object messages:
    val byID: Map[ErrorMessageID, Message => Message] = Map(
        AmbiguousReferenceID -> { case msg: reporting.AmbiguousReference => new AmbiguousReference(msg) }
    )

    class AmbiguousReference(original: reporting.AmbiguousReference)
    extends ReferenceMsg(AmbiguousReferenceID)(using original.msgContext), NoDisambiguation:
        import original.*
        def msg(using Context) = original.msg
        def explain(using Context) =
            val precedent =
                if newPrec == prevPrec then
                    """two name bindings of equal precedence
                      |were introduced in the same scope.""".stripMargin
                else
                    """a name binding of lower precedence
                      |in an inner scope cannot shadow a binding with higher precedence in an outer scope.""".stripMargin

            i"""|The identifier $name is ambiguous because $precedent
                |
                |There are two precedences. At the higher precedence are
                | - Definitions in an enclosing scope
                | - Names introduced by import of a specific name
                |At the lower predendece are all other kinds of bindings:
                | - Inherited definitions
                | - Names introduced by wildcard import
                | - Definitions from packages in other files
                |Note:
                | - When importing, you can avoid naming conflicts by renaming:
                |   ${hl("from")} ... import $name as ${name.show}Tick
                |"""

