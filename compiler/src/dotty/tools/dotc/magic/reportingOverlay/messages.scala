package dotty.tools.dotc
package magic
package reportingOverlay

import reporting.*
import core.*
import Names.*
import typer.Typer.BindingPrec
import Contexts.Context
import ErrorMessageID.*
import Symbols.Symbol
import Decorators.i
import printing.Formatting.{delay, hl}

object messages:
    val byID: Map[ErrorMessageID, Message => Message] = Map(
        AmbiguousReferenceID -> {
            case msg: reporting.AmbiguousReference => new AmbiguousReference(msg)
        },
        DoesNotConformToSelfTypeCantBeInstantiatedID -> {
            case msg: reporting.DoesNotConformToSelfTypeCantBeInstantiated => new DoesNotConformToSelfTypeCantBeInstantiated(msg)
        },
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
                |There are three precedence levels. At the highest precedence are
                | - Definitions in an enclosing scope
                | - Names introduced by import of a specific name
                |At the middle precedence are
                | - Inherited definitions
                |At the lowest precedence are all other kinds of bindings:
                | - Names introduced by wildcard import
                | - Definitions from packages in other files
                |Note:
                | - When importing, you can avoid naming conflicts by renaming:
                |   ${hl("from")} ... import $name as ${name.show}Tick
                |"""

    class DoesNotConformToSelfTypeCantBeInstantiated(original: reporting.DoesNotConformToSelfTypeCantBeInstantiated)
    extends TypeMismatchMsg(original.tp, original.selfType)(DoesNotConformToSelfTypeCantBeInstantiatedID)(using original.msgContext) {
        def msg(using Context) = original.msg + ".\nThe class should be declared `abstract`."
    }

    class UnableToExtendNonOpenClass(pclazz: Symbol)(using Context)
    extends SyntaxMsg(UnableToExtendSealedClassID):
        // We re-use an existingErrID for now. Should be changed when we start to have Magic-specific ErrIDs.
        def msg(using Context) =
            i"$pclazz cannot be extended in a separate file unless it is declared `open`."
        def explain(using Context) =
            """A class can only be extended in a different file as its declaration if it is declared
              |`open`. This restriction may be lifted by enabling the language import `adhocExtensions`
              |for the extending class, for instance like this:
              |
              |    from magic.language import adhocExtensions
              |
              |See the documentation of adhocExtensions for possible use cases.
              """

