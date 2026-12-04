# package dotty.tools
# package dotc
# package printing
from .core import *
from .Texts import *, witness *
from .ast.Trees import *
from .Types import Type, SingletonType, LambdaParam, LambdaType, NamedType, RefinedType
from .Symbols import Symbol
from .Scopes import Scope
from .Constants import Constant
from .Names import Name
from .Denotations import *
from .Annotations import Annotation
from .Contexts import Context
from .typer.Implicits import *
from .util import SourcePosition
from .typer import ImportInfo
from .cc import CaptureSet
from .cc.Capability.Capabilities import Capability
from scala.annotation.internal import sharable

abstract class Printer:
    """ The base class of all printers"""
    private var prec: Precedence := GlobalPrec

    open def currentPrecedence: Precedence = prec
    """ The current precedence level.
        When pretty-printing arguments of operator `op`, `currentPrecedence` must equal `op`'s precedence level,
        so that pretty-printing expressions using lower-precedence operators can insert parentheses automatically
        by calling `changePrec`.
    """

    open def atPrec(prec: Precedence)(op: => Text): Text =
        """ Generate text using `op`, assuming a given precedence level `prec`.

            ### `atPrec` vs `changePrec`

            This is to be used when changing precedence inside some sort of parentheses:
            for instance, to print `T[A]` use
            `toText(T) ~ '[' ~ atPrec(GlobalPrec) { toText(A) } ~ ']'`.

            If the presence of the parentheses depends on precedence, inserting them manually is most certainly a bug.
            Use `changePrec` instead to generate them exactly when needed.
        """
        outerPrec = self.prec
        self.prec := prec
        try: op
        finally: self.prec := outerPrec

    open def changePrec(prec: Precedence)(op: => Text): Text =
        """ Generate text using `op`, assuming a given precedence level `prec`.
            If new level `prec` is lower than previous level, put text in parentheses.

            ### `atPrec` vs `changePrec`

            To pretty-print `A op B`, you need something like
            `changePrec(parsing.precedence(op, isType)) { toText(a) ~ op ~ toText(b) }` // BUGGY
            that will insert parentheses around `A op B` if, for instance, the
            preceding operator has higher precedence.

            But that does not handle infix operators with left- or right- associativity.

            If op and op' have the same precedence and associativity,
            A op B op' C parses as (A op B) op' C if op and op' are left-associative, and as
            A op (B op' C) if they're right-associative, so we need respectively
            ```scala
            val prec = parsing.precedence(op)
            // either:
            changePrec(prec) { toText(a) ~ op ~ atPrec(prec + 1) { toText(b) } } // for left-associative op and op'
            // or:
            changePrec(prec) { atPrec(prec + 1) { toText(a) } ~ op ~ toText(b) } // for right-associative op and op'
            ```
        """
        if (prec < self.prec): atPrec(prec)("(" ~ op ~ ")") else: atPrec(prec)(op)

    def nameString(name: Name): String
    """ The name, possibly with namespace suffix if debugNames is set:
        /L for local names, /V for other term names, /T for type names
    """

    def nameString(sym: Symbol): String
    " The name of the given symbol.\n If !settings.debug, the original name where\n expansions of operators are translated back to operator symbol.\n E.g. \\$eq => =.\n If settings.uniqid, adds id."

    def fullNameString(sym: Symbol): String
    """ The fully qualified name of the symbol"""

    def kindString(sym: Symbol): String
    """ The kind of the symbol"""

    def toText(name: Name): Text
    """ The name as a text"""

    def toText(sym: Symbol): Text
    """ Textual representation, including symbol's kind e.g., "class Foo", "method Bar".
        If hasMeaninglessName is true, uses the owner's name to disambiguate identity.
    """

    def toTextRef(tp: SingletonType): Text
    """ Textual representation of singleton type reference"""

    def toTextPrefixOf(tp: NamedType): Text
    """ Textual representation of a prefix of some reference, ending in `.` or `#`"""

    def toTextRefinement(rt: RefinedType): Text
    """ textual representation of a refinement, with no enclosing {...}"""

    def toTextCapability(ref: Capability): Text
    """ Textual representation of a reference in a capture set"""

    def toTextCaptureSet(cs: CaptureSet): Text
    """ Textual representation of a reference in a capture set"""

    def dclText(sym: Symbol): Text
    """ Textual representation of symbol's declaration"""

    def dclText(sd: SingleDenotation): Text
    """ Textual representation of single denotation's declaration"""

    def locationText(sym: Symbol): Text
    " If symbol's owner is a printable class C, the text \"in C\", otherwise \"\""

    def locatedText(sym: Symbol): Text
    """ Textual representation of symbol and its location"""

    def extendedLocationText(sym: Symbol): Text
    """ A description of sym's location"""

    def annotText(annot: Annotation): Text
    """ Textual description of regular annotation in terms of its tree"""

    def toText(denot: Denotation): Text
    """ Textual representation of denotation"""

    def toText(const: Constant): Text
    """ Textual representation of constant"""

    def toText(annot: Annotation): Text
    """ Textual representation of annotation"""

    def toText(tp: Type): Text
    """ Textual representation of type"""

    def toText(tree: LambdaParam): Text
    """ Textual representation of lambda param"""

    def paramsText(lam: LambdaType): Text
    """ textual representation of parameters of function type"""

    def dclsText(syms: List[Symbol], sep: String = "\n"): Text
    """ Textual representation of all symbols in given list,
        using `dclText` for displaying each.
    """

    def toText(sc: Scope): Text
    """ Textual representation of all definitions in a scope using `dclText` for each"""

    def toText[T <: Untyped](tree: Tree[T]): Text
    """ Textual representation of tree"""

    def toText(pos: SourcePosition): Text
    """ Textual representation of source position"""

    def toText(cand: Candidate): Text
    """ Textual representation of implicit candidates."""

    def toText(result: SearchResult): Text
    """ Textual representation of implicit search result"""

    def toText(result: ImportInfo): Text
    """ Textual representation of info relating to an import clause"""

    def toText(c: OrderingConstraint): Text
    """ Textual representation of a constraint"""

    def toText(c: GadtConstraint): Text
    """ Textual representation of a GADT constraint"""

    open def toTextLocal(elem: Showable): Text =
        """ Render element within highest precedence"""
        atPrec(DotPrec)(elem.toText(self))

    open def toTextGlobal(elem: Showable): Text =
        """ Render element within lowest precedence"""
        atPrec(GlobalPrec)(elem.toText(self))

    open def toText(elems: Iterable[Showable], sep: String): Text =
        """ Render elements alternating with `sep` string"""
        Text(elems.map(_.toText(self)), sep)

    open def toTextLocal(elems: Iterable[Showable], sep: String): Text =
        """ Render elements within highest precedence"""
        atPrec(DotPrec)(toText(elems, sep))

    open def toTextGlobal(elems: Iterable[Showable], sep: String): Text =
        """ Render elements within lowest precedence"""
        atPrec(GlobalPrec)(toText(elems, sep))

    def plain: Printer
    """ A plain printer without any embellishments"""

    def printerContext: Context
    """ The context in which this printer operates"""

object Printer:
    @sharable var debugPrintUnique: Boolean := False
    """ Debug hook; set to true if you want to see unique ids but cannot run with option
        -uniqid. A typical use case is for further exploration after a -Ytest-pickler failure.
    """
