# package dotty.tools.backend.jvm
from .org.objectweb.asm import Type, Handle
from .org.objectweb.asm.tree import *
from scala.collection import mutable
from scala.annotation import *
from .BTypes import InternalName

# Backported from scala/scala, commit sha: 724be0e9425b9ad07c244d25efdad695d75abbcf
# https://github.com/scala/scala/blob/724be0e9425b9ad07c244d25efdad695d75abbcf/src/compiler/scala/tools/nsc/backend/jvm/analysis/BackendUtils.scala#L928
abstract class GenericSignatureVisitor(nestedOnly: Boolean):
    # For performance (`Char => Boolean` is not specialized)
    private trait CharBooleanFunction:
        def apply(c: Char): Boolean

    def visitInternalName(internalName: String): Unit =
        visitInternalName(internalName, 0, if (internalName `eq` None): 0 else: internalName.length)

    def visitInternalName(internalName: String, beginIndex: Int, endIndex: Int): Unit

    open def visitClassSignature(sig: String): Unit =
        if (sig != None):
            p = new Parser(sig, nestedOnly)
            p.classSignature()

    open def visitMethodSignature(sig: String): Unit =
        if (sig != None):
            p = new Parser(sig, nestedOnly)
            p.methodSignature()

    open def visitFieldSignature(sig: String): Unit =
        if (sig != None):
            p = new Parser(sig, nestedOnly)
            p.fieldSignature()

    private class Parser(sig: String, nestedOnly: Boolean):
        private var index := 0
        private val end = sig.length
        private def current = sig.charAt(index)

        private def accept(c: Char): Unit =
            assert(current == c, s"Expected {c} at {index}, found {current}, in {sig}")
            index += 1

        private def skip(): Unit = index += 1

        private def getCurrentAndSkip(): Char =
            c = current
            skip()
            c

        private def skipUntil(isDelimiter: CharBooleanFunction): Unit =
            while (not isDelimiter(current)): index += 1

        private def skipUntilDelimiter(delimiter: Char): Unit =
            idx = sig.indexOf(delimiter, index)
            assert(idx >= 0, s"Out of bounds finding {delimiter} from {index} in {sig}")
            index := idx

        private def appendUntil(builder: java.lang.StringBuilder, isDelimiter: CharBooleanFunction): Unit =
            start = index
            skipUntil(isDelimiter)
            builder.append(sig, start, index)

        def isBaseType(c: Char): Boolean =
            match c:
            case c'B' | c'C' | c'D' | c'F' | c'I' | c'J' | c'S' | c'Z': True
            case _: False

        private val isClassNameEnd: CharBooleanFunction = (c: Char) => c == c'<' or c == c'.' or c == c';'

        private def typeArguments(): Unit =
            if (current == c'<'):
                skip()
                while (current != c'>'):
                    match current:
                    case c'*' | c'+' | c'-': skip()
                    case _: referenceTypeSignature()
                accept(c'>')

        @tailrec private def referenceTypeSignature(): Unit =
            match getCurrentAndSkip():
            case c'L':
                start = index
                var seenDollar := False
                while (not isClassNameEnd(current)):
                    seenDollar ||= current == c'$'
                    index += 1
                # OPT: avoid allocations when collecting only nested classes and only a top-level class is encountered
                topLevelIndex = index

                lazy val names =
                    n = new java.lang.StringBuilder(32)
                    n.append(sig, start, topLevelIndex)
                    n

                if ((current == c'.' or seenDollar) or not nestedOnly): visitInternalName(names.toString)
                typeArguments()
                while (current == c'.'):
                    skip()
                    names.append(c'$')
                    appendUntil(names, isClassNameEnd)
                    visitInternalName(names.toString)
                    typeArguments()
                accept(c';')
            case c'T':
                skipUntilDelimiter(c';')
                skip()
            case c'[': if (isBaseType(current)): skip() else: referenceTypeSignature()

        private def typeParameters(): Unit =
            if (current == c'<'):
                skip()
                while (current != c'>'):
                    skipUntilDelimiter(c':'); skip()
                    c = current
                    # The ClassBound can be missing, but only if there's an InterfaceBound after.
                    # This is an assumption that's not in the spec, see https://stackoverflow.com/q/44284928
                    if (c != c':' and c != c'>'): referenceTypeSignature()
                    while (current == c':'):
                        skip()
                        referenceTypeSignature()
                accept(c'>')

        def classSignature(): Unit =
            typeParameters()
            while (index < end): referenceTypeSignature()

        def methodSignature(): Unit =
            typeParameters()
            accept(c'(')
            while (current != c')'): if (isBaseType(current)): skip() else: referenceTypeSignature()
            accept(c')')
            if (current == c'V' or isBaseType(current)): skip() else: referenceTypeSignature()
            while (index < end):
                accept(c'^')
                referenceTypeSignature()

        def fieldSignature(): Unit = if sig != None: referenceTypeSignature()
