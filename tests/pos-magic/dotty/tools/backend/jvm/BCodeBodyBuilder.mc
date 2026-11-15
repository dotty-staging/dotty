# package dotty.tools
# package backend
# package jvm
from scala.annotation import switch, tailrec
from scala.collection.mutable import SortedMap
from org.objectweb import asm
from org.objectweb.asm import Handle, Opcodes
from BCodeHelpers import InvokeStyle
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.core.Constants import *
from dotty.tools.dotc.core.Flags import Label as LabelFlag, *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.core.StdNames import nme, str
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.transform import Erasure
from dotty.tools.dotc.util.Spans import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Phases import *
from dotty.tools.dotc.core.Decorators import em
from dotty.tools.dotc.core.Names import *
from dotty.tools.dotc import report
from dotty.tools.dotc.ast.Trees import SyntheticUnit
from dotty.tools.dotc.ast import Positioned
from tpd import *
from SymbolUtils import *
from dotty.tools.dotc.util import SrcPos

#[
 *
 *  @author  Miguel Garcia, http://lamp.epfl.ch/~magarcia/ScalaCompilerCornerReloaded/
 *  @version 1.0
 *
]#
trait BCodeBodyBuilder(val primitives: ScalaPrimitives) extends BCodeSkelBuilder:
    #[
     * Functionality to build the body of ASM MethodNode, except for `synchronized` and `try` expressions.
    ]#
    trait PlainBodyBuilder extends PlainSkelBuilder:
        private object DesugaredSelect:
            private val desugared = new java.util.IdentityHashMap[Type, tpd.Select]

            def cached(i: Ident)(using Context): Option[tpd.Select] =
                var found := desugared.get(i.tpe)
                if (found == None):
                    match tpd.desugarIdent(i):
                    case (sel: tpd.Select):
                        desugared.put(i.tpe, sel)
                        found := sel
                    case _: ()
                Option(found)

            def unapply(s: tpd.Tree)(using Context): Option[(Tree, Name)] =
                match s:
                case (t: tpd.Select): Some((t.qualifier, t.name))
                case (t: Ident): cached(t).map(c => (c.qualifier, c.name))
                case _: `None`

        #[ ---------------- helper utils for generating methods and code ---------------- ]#

        def emit(opc: Int): Unit = mnode.visitInsn(opc)

        def emitZeroOf(tk: BType): Unit =
            match tk:
            case BOOL: bc.boolconst(False)
            case BYTE | SHORT | CHAR | INT: bc.iconst(0)
            case LONG: bc.lconst(0)
            case FLOAT: bc.fconst(0)
            case DOUBLE: bc.dconst(0)
            case UNIT: ()
            case _: emit(asm.Opcodes.ACONST_NULL)

        #[
         * Emits code that adds nothing to the operand stack.
         * Two main cases: `tree` is an assignment,
         * otherwise an `adapt()` to UNIT is performed if needed.
        ]#
        def genStat(tree: Tree)(using Context): Unit =
            lineNumber(tree)
            match tree:
            case Assign(DesugaredSelect(qual, _) as lhs, rhs):
                val savedStackSize = stack.recordSize()
                val isStatic = lhs.symbol.isStaticMember
                if (not isStatic):
                    val qualTK = genLoad(qual)
                    stack.push(qualTK)
                genLoad(rhs, symInfoTK(lhs.symbol))
                stack.restoreSize(savedStackSize)
                lineNumber(tree)
                # receiverClass is used in the bytecode to access the field. using sym.owner may lead to IllegalAccessError
                val receiverClass = qual.tpe.typeSymbol
                fieldStore(lhs.symbol, receiverClass)
            case Assign(lhs, rhs):
                val s = lhs.symbol
                val Local(tk, _, idx, _) = locals.getOrMakeLocal(s)
                match rhs:
                case Apply(Select(larg: Ident, nme.ADD), Literal(x) :: Nil) if larg.symbol == s and tk.isIntSizedType and x.isShortRange:
                    lineNumber(tree)
                    bc.iinc(idx, x.intValue)
                case Apply(Select(larg: Ident, nme.SUB), Literal(x) :: Nil) if larg.symbol == s and tk.isIntSizedType and Constant(-x.intValue).isShortRange:
                    lineNumber(tree)
                    bc.iinc(idx, -x.intValue)
                case _:
                    genLoad(rhs, tk)
                    lineNumber(tree)
                    bc.store(idx, tk)
            case _: genLoad(tree, UNIT)

        #[ Generate code for primitive arithmetic operations. ]#
        def genArithmeticOp(tree: Tree, code: Int)(using Context): BType =
            match tree:
            case Apply(DesugaredSelect(larg, _) as fun, args):
                var resKind := tpeTK(larg)
                assert(
                    resKind.isNumericType or (resKind == BOOL),
                    s"{resKind} is not a numeric or boolean type [operation: {fun.symbol}]"
                )
                from ScalaPrimitivesOps import *
                match args:
                # unary operation
                case Nil:
                    genLoad(larg, resKind)
                    match code:
                    case POS: ()  # nothing
                    case NEG: bc.neg(resKind)
                    case NOT: bc.genPrimitiveNot(resKind)
                    case _: raise new AssertionError(s"Unknown unary operation: {fun.symbol.showFullName} code: {code}")
                # binary operation
                case rarg :: Nil:
                    val isShift = isShiftOp(code)
                    resKind := tpeTK(larg).maxType(if (isShift): INT else: tpeTK(rarg), bTypes.ObjectRef)
                    if (isShift or isBitwiseOp(code)):
                        assert(
                            resKind.isIntegralType or (resKind == BOOL),
                            s"{resKind} incompatible with arithmetic modulo operation."
                        )
                    genLoad(larg, resKind)
                    stack.push(resKind)
                    genLoad(rarg, if (isShift): INT else: resKind)
                    stack.pop()
                    match (code: @switch):
                    case ADD: bc.add(resKind)
                    case SUB: bc.sub(resKind)
                    case MUL: bc.mul(resKind)
                    case DIV: bc.div(resKind)
                    case MOD: bc.rem(resKind)
                    case OR | XOR | AND: bc.genPrimitiveLogical(code, resKind)
                    case LSL | LSR | ASR: bc.genPrimitiveShift(code, resKind)
                    case _: raise new AssertionError(s"Unknown primitive: {fun.symbol}[{code}]")
                case _: raise new AssertionError(s"Too many arguments for primitive function: {tree}")
                lineNumber(tree)
                resKind

        #[ Generate primitive array operations. ]#
        def genArrayOp(tree: Tree, code: Int, expectedType: BType)(using Context): BType =
            match tree:
            case Apply(DesugaredSelect(arrayObj, _), args):
                from ScalaPrimitivesOps import *
                val k = tpeTK(arrayObj)
                genLoad(arrayObj, k)
                val elementType = k.asArrayBType.componentType
                var generatedType := expectedType
                if (isArrayGet(code)):
                    # load argument on stack
                    assert(args.length == 1, s"Too many arguments for array get operation: {tree}")
                    stack.push(k)
                    genLoad(args.head, INT)
                    stack.pop()
                    generatedType := elementType
                    bc.aload(elementType)
                else if (isArraySet(code)):
                    val List(a1, a2) = args
                    stack.push(k)
                    genLoad(a1, INT)
                    stack.push(INT)
                    genLoad(a2)
                    stack.pop(2)
                    generatedType := UNIT
                    bc.astore(elementType)
                else:
                    generatedType := INT
                    emit(asm.Opcodes.ARRAYLENGTH)
                lineNumber(tree)
                generatedType

        def genLoadIfTo(tree: If, expectedType: BType, dest: LoadDestination)(using Context): BType =
            match tree:
            case If(condp, thenp, elsep):
                val success = new asm.Label
                val failure = new asm.Label
                val hasElse = not elsep.hasAttachment(SyntheticUnit)
                genCond(condp, success, failure, targetIfNoJump = success)
                markProgramPoint(success)
                if dest == LoadDestination.FallThrough:
                    if hasElse:
                        val thenKind = tpeTK(thenp)
                        val elseKind = tpeTK(elsep)
                        def hasUnitBranch = (thenKind == UNIT or elseKind == UNIT) and expectedType == UNIT
                        val resKind = if (hasUnitBranch): UNIT else: tpeTK(tree)
                        val postIf = new asm.Label
                        genLoadTo(thenp, resKind, LoadDestination.Jump(postIf, stack.recordSize()))
                        markProgramPoint(failure)
                        genLoadTo(elsep, resKind, LoadDestination.FallThrough)
                        markProgramPoint(postIf)
                        resKind
                    else:
                        genLoad(thenp, UNIT)
                        markProgramPoint(failure)
                        UNIT
                else:
                    genLoadTo(thenp, expectedType, dest)
                    markProgramPoint(failure)
                    if hasElse: genLoadTo(elsep, expectedType, dest)
                    else:
                        lineNumber(tree.cond)
                        genAdaptAndSendToDest(UNIT, expectedType, dest)
                    expectedType

        def genPrimitiveOp(tree: Apply, expectedType: BType, code: Int)(using Context): BType =
            match (tree: @unchecked):
            case Apply(DesugaredSelect(receiver, _) as fun, _):
                val sym = tree.symbol
                from ScalaPrimitivesOps import *
                if (isArithmeticOp(code)): genArithmeticOp(tree, code)
                else if (code == CONCAT): genStringConcat(tree)
                else if (code == HASH): genScalaHash(receiver)
                else if (isArrayOp(code)): genArrayOp(tree, code, expectedType)
                else if (isLogicalOp(code) or isComparisonOp(code)):
                    val success = new asm.Label
                    val failure = new asm.Label
                    val after = new asm.Label
                    genCond(tree, success, failure, targetIfNoJump = success)
                    # success block
                    markProgramPoint(success)
                    bc.boolconst(True)
                    bc.goTo(after)
                    # failure block
                    markProgramPoint(failure)
                    bc.boolconst(False)
                    # after
                    markProgramPoint(after)
                    BOOL
                else if (isCoercion(code)):
                    genLoad(receiver)
                    lineNumber(tree)
                    genCoercion(code)
                else:
                    raise:
                        new AssertionError(s"Primitive operation not handled yet: {sym.showFullName}({fun.symbol.name}) at: {tree.span}")

        def genLoad(tree: Tree)(using Context): BType =
            val generatedType = tpeTK(tree)
            genLoad(tree, generatedType)
            generatedType

        #[ Generate code for trees that produce values on the stack ]#
        def genLoad(tree: Tree, expectedType: BType)(using Context): Unit =
            genLoadTo(tree, expectedType, LoadDestination.FallThrough)

        #[ Generate code for trees that produce values, sent to a given `LoadDestination`. ]#
        def genLoadTo(tree: Tree, expectedType: BType, dest: LoadDestination)(using Context): Unit =
            var generatedType: BType | Null := expectedType
            var generatedDest := LoadDestination.FallThrough
            lineNumber(tree)
            match tree:
            case ValDef(_, _, _) as tree:
                val sym = tree.symbol
                #[ most of the time, !locals.contains(sym), unless the current activation of genLoad() is being called
                   while duplicating a finalizer that contains this ValDef. ]#
                val loc = locals.getOrMakeLocal(sym)
                val Local(tk, _, idx, isSynth) = loc
                if (tree.rhs == tpd.EmptyTree): emitZeroOf(tk) else: genLoad(tree.rhs, tk)
                bc.store(idx, tk)
                val localVarStart = currProgramPoint()
                if (not isSynth): #[ there are case <synthetic> ValDef's emitted by patmat ]# varsInScope := ((sym, localVarStart)) :: varsInScope.nn
                generatedType := UNIT
            case If(_, _, _) as t:
                generatedType := genLoadIfTo(t, expectedType, dest)
                generatedDest := dest
            case Labeled(_, _) as t:
                generatedType := genLabeledTo(t, expectedType, dest)
                generatedDest := dest
            case (r: Return):
                genReturn(r)
                generatedDest := LoadDestination.Return
            case WhileDo(_, _) as t:
                generatedDest := genWhileDo(t)
                generatedType := UNIT
            case Try(_, _, _) as t: generatedType := genLoadTry(t)
            case (t: Apply) if t.fun.symbol `eq` defn.throwMethod:
                val thrownExpr = t.args.head
                val thrownKind = tpeTK(thrownExpr)
                genLoadTo(thrownExpr, thrownKind, LoadDestination.Throw)
                generatedDest := LoadDestination.Throw
            case New(tpt):
                raise:
                    new AssertionError(s"Unexpected New({tpt.tpe.showSummary()}/{tpt}) reached GenBCode.\n" + "  Call was genLoad" + ((tree, expectedType)))
            case Closure(env, call, tpt) as t:
                val functionalInterface: Symbol = if not tpt.isEmpty: tpt.tpe.classSymbol else: t.tpe.classSymbol
                val (fun, args) =
                    match call:
                    case Apply(fun, args): (fun, args)
                    case DesugaredSelect(_, _) as t: (t, Nil)  # TODO: use Select
                    case Ident(_) as t: (t, Nil)
                val savedStackSize = stack.recordSize()
                if (not fun.symbol.isStaticMember):
                    # load receiver of non-static implementation of lambda

                    # darkdimius: I haven't found in spec `this` reference should go
                    # but I was able to derive it by reading
                    # AbstractValidatingLambdaMetafactory.validateMetafactoryArgs

                    val DesugaredSelect(prefix, _) = (fun: @unchecked)
                    val prefixTK = genLoad(prefix)
                    stack.push(prefixTK)
                genLoadArguments(env, fun.symbol.info.firstParamTypes.map(bTypeLoader.bTypeFromType))
                stack.restoreSize(savedStackSize)
                generatedType := genInvokeDynamicLambda(fun.symbol, env.size, functionalInterface)
            case Apply(_, _) as app: generatedType := genApply(app, expectedType)
            case This(qual):
                val sym = tree.symbol
                val symIsModuleClass = sym.`is`(ModuleClass)
                assert(
                    sym == claszSymbol or symIsModuleClass,
                    s"Trying to access the this of another class: tree.symbol = {sym}, class symbol = {claszSymbol} compilation unit: {ctx.compilationUnit}"
                )
                if (symIsModuleClass and sym != claszSymbol): generatedType := genLoadModule(tree)
                else:
                    mnode.visitVarInsn(asm.Opcodes.ALOAD, 0)
                    # When compiling Array.scala, the constructor invokes `Array.this.super.<init>`. The expectedType
                    # is `[Object` (computed by typeToBType, the type of This(Array) is `Array[T]`). If we would set
                    # the generatedType to `Array` below, the call to adapt at the end would fail. The situation is
                    # similar for primitives (`I` vs `Int`).
                    if (sym != defn.ArrayClass and not sym.isPrimitiveValueClass):
                        generatedType := bTypeLoader.classBTypeFromSymbol(claszSymbol)
            case DesugaredSelect(Ident(nme.EMPTY_PACKAGE), module):
                assert(
                    tree.symbol.`is`(Module),
                    s"Selection of non-module from empty package: {tree} sym: {tree.symbol} at: {tree.span}"
                )
                genLoadModule(tree)
            case DesugaredSelect(qualifier, _):
                val sym = tree.symbol
                generatedType := symInfoTK(sym)
                val qualSafeToElide = tpd.isIdempotentExpr(qualifier)
                def genLoadQualUnlessElidable(): Unit = if (not qualSafeToElide): genLoadQualifier(tree)
                # receiverClass is used in the bytecode to access the field. using sym.owner may lead to IllegalAccessError
                def receiverClass = qualifier.tpe.typeSymbol
                if (sym.`is`(Module)):
                    genLoadQualUnlessElidable()
                    genLoadModule(tree)
                else if (sym.isStaticMember):
                    genLoadQualUnlessElidable()
                    fieldLoad(sym, receiverClass)
                else:
                    genLoadQualifier(tree)
                    fieldLoad(sym, receiverClass)
            case Ident(name) as t:
                val sym = tree.symbol
                val tk = symInfoTK(sym)
                generatedType := tk
                if (not sym.`is`(Package)): if (sym.`is`(Module)): genLoadModule(sym) else: locals.load(sym)
            case Literal(value) as l:
                if (value.tag != UnitTag):
                    match (value.tag, expectedType):
                    case (IntTag, LONG):
                        bc.lconst(value.longValue)
                        generatedType := LONG
                    case (FloatTag, DOUBLE):
                        bc.dconst(value.doubleValue)
                        generatedType := DOUBLE
                    case (NullTag, _):
                        bc.nullconst()
                        generatedType := None
                    case _:
                        genConstant(value, l.srcPos)
                        generatedType := tpeTK(tree)
            case Block(stats, expr) as blck:
                if (stats.isEmpty): genLoadTo(expr, expectedType, dest) else: genBlockTo(blck, expectedType, dest)
                generatedDest := dest
            case Typed(Super(_, _), _):
                genLoadTo(tpd.This(claszSymbol.asClass), expectedType, dest)
                generatedDest := dest
            case Typed(expr, _):
                genLoadTo(expr, expectedType, dest)
                generatedDest := dest
            case Assign(_, _):
                generatedType := UNIT
                genStat(tree)
            case (av: tpd.JavaSeqLiteral): generatedType := genArrayValue(av)
            case Match(_, _) as mtch:
                generatedType := genMatchTo(mtch, expectedType, dest)
                generatedDest := dest
            case tpd.EmptyTree: if (expectedType != UNIT): emitZeroOf(expectedType)
            case (t: TypeApply): #[ dotty specific ]# generatedType := genTypeApply(t)
            case _:
                raise new AssertionError(s"Unexpected tree in genLoad: {tree}/{tree.getClass} at: {tree.span}")
            # emit conversion and send to the right destination
            if generatedDest == LoadDestination.FallThrough:
                genAdaptAndSendToDest(generatedType, expectedType, dest)
        end genLoadTo

        def genAdaptAndSendToDest(generatedType: BType | Null, expectedType: BType, dest: LoadDestination)(using Context): Unit =
            if generatedType != expectedType: adapt(generatedType, expectedType)
            match dest:
            case LoadDestination.FallThrough: ()
            case LoadDestination.Jump(label, targetStackSize):
                val stackDiff = stack.heightDiffWrt(targetStackSize)
                if stackDiff != 0:
                    if expectedType == UNIT: bc.dropMany(stackDiff)
                    else:
                        val loc = locals.makeTempLocal(expectedType)
                        bc.store(loc.idx, expectedType)
                        bc.dropMany(stackDiff)
                        bc.load(loc.idx, expectedType)
                bc.goTo(label)
            case LoadDestination.Return: bc.emitRETURN(returnType)
            case LoadDestination.Throw:
                val thrownType = expectedType
                # `throw null` is valid although scala.Null (as defined in src/library-aux) isn't a subtype of Throwable.
                # Similarly for scala.Nothing (again, as defined in src/library-aux).
                assert:
                    thrownType.isNull or thrownType.isNothing
                    or thrownType.asClassBType.isSubtypeOf(bTypes.jlThrowableRef)
                emit(asm.Opcodes.ATHROW)
        end genAdaptAndSendToDest

        # ---------------- field load and store ----------------

        #[
         * must-single-thread
        ]#
        def fieldLoad(field: Symbol, hostClass: Symbol | Null = None)(using Context): Unit =
            fieldOp(field, isLoad = True, hostClass)

        #[
         * must-single-thread
        ]#
        def fieldStore(field: Symbol, hostClass: Symbol | Null = None)(using Context): Unit =
            fieldOp(field, isLoad = False, hostClass)

        #[
         * must-single-thread
        ]#
        private def fieldOp(field: Symbol, isLoad: Boolean, specificReceiver: Symbol | Null)(using Context): Unit =
            val useSpecificReceiver = specificReceiver != None and not field.isScalaStatic

            val owner =
                bTypeLoader.classBTypeFromSymbol(if (useSpecificReceiver): specificReceiver.nn else: field.owner).internalName

            val fieldJName = field.javaSimpleName
            val fieldDescr = symInfoTK(field).descriptor
            val isStatic = field.isStaticMember

            val opc =
                if (isLoad): if (isStatic): asm.Opcodes.GETSTATIC else: asm.Opcodes.GETFIELD
                else if (isStatic): asm.Opcodes.PUTSTATIC
                else: asm.Opcodes.PUTFIELD

            mnode.visitFieldInsn(opc, owner, fieldJName, fieldDescr)

        # ---------------- emitting constant values ----------------

        #[
         * For ClazzTag:
         *   must-single-thread
         * Otherwise it's safe to call from multiple threads.
        ]#
        private def genConstant(const: Constant, pos: SrcPos)(using Context): Unit =
            match (const.tag: @switch):
            case BooleanTag: bc.boolconst(const.booleanValue)
            case ByteTag: bc.iconst(const.byteValue)
            case ShortTag: bc.iconst(const.shortValue)
            case CharTag: bc.iconst(const.charValue)
            case IntTag: bc.iconst(const.intValue)
            case LongTag: bc.lconst(const.longValue)
            case FloatTag: bc.fconst(const.floatValue)
            case DoubleTag: bc.dconst(const.doubleValue)
            case UnitTag: ()
            case StringTag:
                if BCodeUtils.checkConstantStringLength(const.stringValue): mnode.visitLdcInsn(const.stringValue)
                else:
                    # Emit a fake constant anyway so the resulting bytecode is valid, even if wrong (e.g., if the optimizer consumes it)
                    mnode.visitLdcInsn("<string too long>")
                    report.error("String constant is too long for the JVM", pos)
            case NullTag: emit(asm.Opcodes.ACONST_NULL)
            case ClazzTag:
                val tp = bTypeLoader.bTypeFromType(const.typeValue)
                if tp.isPrimitive:
                    val boxedClass = bTypes.boxedClassOfPrimitive(tp.asPrimitiveBType)
                    mnode.visitFieldInsn(asm.Opcodes.GETSTATIC, boxedClass.internalName, "TYPE", #[ field name ]# "Ljava/lang/Class;")
                else:
                    val toASM = tp.toASMType
                    if BCodeUtils.checkConstantStringLength(toASM.getInternalName): mnode.visitLdcInsn(toASM)
                    else:
                        # Emit a fake constant anyway so the resulting bytecode is valid, even if wrong (e.g., if the optimizer consumes it)
                        mnode.visitLdcInsn("<type name too long>")
                        report.error("Type name is too long for the JVM", pos)
            case _: raise new AssertionError(s"Unknown constant value: {const}")

        private def genLabeledTo(tree: Labeled, expectedType: BType, dest: LoadDestination)(using Context): BType =
            match tree:
            case Labeled(bind, expr):
                val labelSym = bind.symbol
                if dest == LoadDestination.FallThrough:
                    val resKind = tpeTK(tree)
                    val jumpTarget = new asm.Label
                    registerJumpDest(labelSym, resKind, LoadDestination.Jump(jumpTarget, stack.recordSize()))
                    genLoad(expr, resKind)
                    markProgramPoint(jumpTarget)
                    resKind
                else:
                    registerJumpDest(labelSym, expectedType, dest)
                    genLoadTo(expr, expectedType, dest)
                    expectedType

        private def genReturn(r: Return)(using Context): Unit =
            val expr: Tree = r.expr
            val fromSym: Symbol = if (r.`from`.symbol.`is`(LabelFlag)): r.`from`.symbol else: NoSymbol
            if (NoSymbol == fromSym):
                # return from enclosing method
                match cleanups:
                case Nil:
                    # not an assertion: !shouldEmitCleanup (at least not yet, pendingCleanups() may still have to run, and reset `shouldEmitCleanup`.
                    genLoadTo(expr, returnType, LoadDestination.Return)
                case nextCleanup :: rest:
                    genLoad(expr, returnType)
                    lineNumber(r)
                    val saveReturnValue = (returnType != UNIT)
                    if (saveReturnValue):
                        # regarding return value, the protocol is: in place of a `return-stmt`, a sequence of `adapt, store, jump` are inserted.
                        if (earlyReturnVar == None):
                            earlyReturnVar := locals.makeLocal(returnType, "earlyReturnVar", expr.tpe, expr.span)
                        locals.store(earlyReturnVar.nn)
                    bc.goTo(nextCleanup)
                    shouldEmitCleanup := True
            else:
                # return from labeled
                assert(fromSym.`is`(LabelFlag), fromSym)
                assert(not fromSym.`is`(Method), fromSym)
                #[ TODO At the moment, we disregard cleanups, because by construction we don't have return-from-labels
                 * that cross cleanup boundaries. However, in theory such crossings are valid, so we should take care
                 * of them.
                ]#
                val (exprExpectedType, exprDest) = findJumpDest(fromSym)
                genLoadTo(expr, exprExpectedType, exprDest)
        # end of genReturn()

        def genWhileDo(tree: WhileDo)(using Context): LoadDestination =
            match tree:
            case WhileDo(cond, body):
                val isInfinite = cond == tpd.EmptyTree
                val loop = new asm.Label
                markProgramPoint(loop)
                if isInfinite:
                    val dest = LoadDestination.Jump(loop, stack.recordSize())
                    genLoadTo(body, UNIT, dest)
                    dest
                else:
                    match body:
                    case Literal(value) if value.tag == UnitTag:
                        # this is the shape of do..while loops
                        val exitLoop = new asm.Label
                        genCond(cond, loop, exitLoop, targetIfNoJump = exitLoop)
                        markProgramPoint(exitLoop)
                    case _:
                        val success = new asm.Label
                        val failure = new asm.Label
                        genCond(cond, success, failure, targetIfNoJump = success)
                        markProgramPoint(success)
                        genLoadTo(body, UNIT, LoadDestination.Jump(loop, stack.recordSize()))
                        markProgramPoint(failure)
                    LoadDestination.FallThrough

        def genTypeApply(t: TypeApply)(using Context): BType =
            match (t: @unchecked):
            case TypeApply(DesugaredSelect(obj, _) as fun, targs):
                val sym = fun.symbol

                val cast =
                    if (sym == defn.Any_isInstanceOf): False
                    else if (sym == defn.Any_asInstanceOf): True
                    else:
                        raise new AssertionError(s"Unexpected type application {fun}[sym: {sym.showFullName}] in: {t}")

                val l = tpeTK(obj)
                val r = tpeTK(targs.head)
                genLoadQualifier(fun)
                # TODO @lry make pattern match
                if (l.isPrimitive and r.isPrimitive): genConversion(l, r, cast)
                else if (l.isPrimitive):
                    bc.drop(l)
                    if (cast):
                        mnode.visitTypeInsn(
                            asm.Opcodes.NEW,
                            bTypeLoader.classBTypeFromSymbol(defn.ClassCastExceptionClass).internalName
                        )
                        bc.dup(bTypes.ObjectRef)
                        emit(asm.Opcodes.ATHROW)
                    else: bc.boolconst(False)
                else if (r.isPrimitive and cast):
                    raise:
                        new AssertionError(s"Erasure should have added an unboxing operation to prevent this cast. Tree: {t}")
                else if (r.isPrimitive): bc.isInstance(bTypes.boxedClassOfPrimitive(r.asPrimitiveBType))
                else:
                    assert(r.isRef, r)  # ensure that it's not a method
                    genCast(r.asRefBType, cast)
                if (cast): r else: BOOL
        # end of genTypeApply()

        private def mkArrayConstructorCall(arr: ArrayBType, app: Apply, args: List[Tree])(using Context) =
            val dims = arr.dimension
            var elemKind := arr.elementType
            val argsSize = args.length
            if (argsSize > dims):
                report.error(
                    em"too many arguments for array constructor: found {args.length} but array has only {dims} dimension(s)",
                    ctx.source.atSpan(app.span)
                )
            if (argsSize < dims):
                #[ In one step:
                 *   elemKind = new BType(BType.ARRAY, arr.off + argsSize, arr.len - argsSize)
                 * however the above does not enter a TypeName for each nested arrays in chrs.
                ]#
                for i in args.length `until` dims: elemKind := ArrayBType(elemKind)
            genLoadArguments(args, List.fill(args.size)(INT))
            match (argsSize #[: @switch]#):
            case 1: bc.newarray(elemKind)
            case _:
                val descr = ("[" * argsSize) + elemKind.descriptor  # denotes the same as: arrayN(elemKind, argsSize).descriptor
                mnode.visitMultiANewArrayInsn(descr, argsSize)

        private def genApply(app: Apply, expectedType: BType)(using Context): BType =
            var generatedType := expectedType
            lineNumber(app)
            match app:
            case Apply(_, args) if app.symbol `eq` defn.newArrayMethod:
                val List(elemClaz, Literal(c: Constant), av: tpd.JavaSeqLiteral) = (args: @unchecked)
                generatedType := bTypeLoader.bTypeFromType(c.typeValue)
                mkArrayConstructorCall(generatedType.asArrayBType, app, av.elems)
            case Apply(TypeApply(fun, _) as t, args):
                generatedType :=
                    if (t.symbol `ne` defn.Object_synchronized): genTypeApply(t)
                    else:
                        genLoadQualifier(fun)
                        genSynchronized(app, args, expectedType)
            case Apply(DesugaredSelect(Super(superQual, _) as superRef, _) as fun, args):
                # 'super' call: Note: since constructors are supposed to
                # return an instance of what they construct, we have to take
                # special care. On JVM they are 'void', and Scala forbids (syntactically)
                # to call super constructors explicitly and/or use their 'returned' value.
                # therefore, we can ignore this fact, and generate code that leaves nothing
                # on the stack (contrary to what the type in the AST says).

                # scala/bug#10290: qual can be `this.$outer()` (not just `this`), so we call genLoad (not just ALOAD_0)
                val superQualTK = genLoad(superQual)
                stack.push(superQualTK)
                genLoadArguments(args, paramTKs(app))
                stack.pop()

                # The receiver in bytecode should be based on the call site qualifier type,
                # instead of method declaration owner class
                # (`fun.symbol.owner`, which is default receiver type in `genCallMethod`).
                # This avoids IllegalAccessError when the declaration owner is less accessible than the
                # direct superclass (see https://github.com/scala/scala3/issues/22628).
                val specificReceiver =
                    match superRef.tpe.dealias:
                    case (superType: SuperType):
                        val sym = superType.supertpe.typeSymbol
                        if (sym.isClass and not isEmittedInterface(sym)): sym else: None
                    case _: None

                generatedType := genCallMethod(fun.symbol, InvokeStyle.Super, app, specificReceiver)
            # 'new' constructor call: Note: since constructors are
            # thought to return an instance of what they construct,
            # we have to 'simulate' it by DUPlicating the freshly created
            # instance (on JVM, <init> methods return VOID).
            case Apply(DesugaredSelect(New(tpt), nme.CONSTRUCTOR) as fun, args):
                val ctor = fun.symbol
                assert(ctor.isClassConstructor, s"'new' call to non-constructor: {ctor.name}")
                generatedType := bTypeLoader.bTypeFromType(tpt.tpe)
                assert(generatedType.isRef, s"Non reference type cannot be instantiated: {generatedType}")
                match generatedType:
                case (arr: ArrayBType): mkArrayConstructorCall(arr, app, args)
                case (rt: ClassBType):
                    assert(
                        bTypeLoader.classBTypeFromSymbol(ctor.owner) == rt,
                        s"Symbol {ctor.owner.showFullName} is different from {rt}"
                    )
                    mnode.visitTypeInsn(asm.Opcodes.NEW, rt.internalName)
                    bc.dup(generatedType)
                    stack.push(rt)
                    stack.push(rt)
                    genLoadArguments(args, paramTKs(app))
                    stack.pop(2)
                    genCallMethod(ctor, InvokeStyle.Special, app)
                case _: raise new AssertionError(s"Cannot instantiate {tpt} of kind: {generatedType}")
            case Apply(fun, List(expr)) if Erasure.Boxing.isBox(fun.symbol) and fun.symbol.denot.owner != defn.UnitModuleClass:
                val nativeKind = tpeTK(expr)
                genLoad(expr, nativeKind)
                val returnType = bTypes.boxedClassOfPrimitive(nativeKind.asPrimitiveBType)
                val methodName = "boxTo" + returnType.simpleName
                bc.invokestatic(
                    ClassBType.scalaRuntimeBoxesRunTimeInternalName,
                    methodName,
                    BTypes.methodDescriptor(nativeKind, returnType),
                    itf = False,
                    app
                )
                generatedType := returnType
            case Apply(fun, List(expr)) if Erasure.Boxing.isUnbox(fun.symbol) and fun.symbol.denot.owner != defn.UnitModuleClass:
                genLoad(expr)
                val boxType = bTypeLoader.bTypeFromType(app.tpe)
                generatedType := boxType
                val methodName = "unboxTo" + boxType.asPrimitiveBType.name
                bc.invokestatic(
                    ClassBType.scalaRuntimeBoxesRunTimeInternalName,
                    methodName,
                    BTypes.methodDescriptor(bTypes.ObjectRef, boxType),
                    itf = False,
                    app
                )
            case Apply(fun, args) as app:
                val sym = fun.symbol
                match primitives.getPrimitive(fun):
                case Some(prim): generatedType := genPrimitiveOp(app, expectedType, prim)
                case `None`:
                    val invokeStyle =
                        if (sym.isStaticMember): InvokeStyle.Static
                        else if (sym.`is`(Private) or sym.isClassConstructor): InvokeStyle.Special
                        else if (app.hasAttachment(BCodeHelpers.UseInvokeSpecial)): InvokeStyle.Special
                        else: InvokeStyle.Virtual

                    val savedStackSize = stack.recordSize()
                    if invokeStyle.hasInstance: stack.push(genLoadQualifier(fun))
                    genLoadArguments(args, paramTKs(app))
                    stack.restoreSize(savedStackSize)
                    val DesugaredSelect(qual, name) = (fun: @unchecked)  # fun is a Select, also checked in genLoadQualifier
                    val isArrayClone = name == nme.clone_ and qual.tpe.widen.isInstanceOf[JavaArrayType]
                    if (isArrayClone):
                        # Special-case Array.clone, introduced in 36ef60e. The goal is to generate this call
                        # as "[I.clone" instead of "java/lang/Object.clone". This is consistent with javac.
                        # Arrays have a public method `clone` (jls 10.7).
                        #
                        # The JVMS is not explicit about this, but that receiver type can be an array type
                        # descriptor (instead of a class internal name):
                        #   invokevirtual  #2; //Method "[I".clone:()Ljava/lang/Object
                        #
                        # Note that using `Object.clone()` would work as well, but only because the JVM
                        # relaxes protected access specifically if the receiver is an array:
                        #   http://hg.openjdk.java.net/jdk8/jdk8/hotspot/file/87ee5ee27509/src/share/vm/interpreter/linkResolver.cpp#l439
                        # Example: `class C { override def clone(): Object = "hi" }`
                        # Emitting `def f(c: C) = c.clone()` as `Object.clone()` gives a VerifyError.
                        val target: String = tpeTK(qual).asRefBType.classOrArrayType
                        val methodBType = bTypeLoader.methodBTypeFromSymbol(sym)
                        bc.invokevirtual(target, sym.javaSimpleName, methodBType.descriptor, app)
                        generatedType := methodBType.returnType
                    else:
                        val receiverClass =
                            if (not invokeStyle.isVirtual):
                                # use the qualifier as owner like javac (JLS 13.1), the method may be inherited
                                val qualSym = qual.tpe.typeSymbol
                                if invokeStyle == InvokeStyle.Static and sym.`is`(JavaDefined) and qualSym.isJavaStaticsClass:
                                    assert(
                                        qualSym == sym.owner or not sym.owner.companionClass.`is`(Trait),
                                        s"static interface method {sym.showFullName} called through {qualSym.showFullName}"
                                    )
                                    qualSym
                                else: None
                            else:
                                # receiverClass is used in the bytecode to as the method receiver. using sym.owner
                                # may lead to IllegalAccessErrors, see 9954eaf / aladdin bug 455.
                                val qualSym = qual.tpe.typeSymbol
                                if qualSym == defn.ArrayClass:
                                    # For invocations like `Array(1).hashCode` or `.wait()`, use Object as receiver
                                    # in the bytecode. Using the array descriptor (like we do for clone above) seems
                                    # to work as well, but it seems safer not to change this. Javac also uses Object.
                                    # Note that array apply/update/length are handled by isPrimitive (above).
                                    assert(sym.owner == defn.ObjectClass, s"unexpected array call: {app}")
                                    defn.ObjectClass
                                else if qualSym == defn.NullClass or qualSym == defn.NothingClass: None
                                else: qualSym
                                # when explicitly calling, e.g., `null.hashCode`, or `???.getClass`

                        generatedType := genCallMethod(sym, invokeStyle, app, receiverClass)
            generatedType
        # end of genApply()

        private def genArrayValue(av: tpd.JavaSeqLiteral)(using Context): BType =
            val tpt =
                match av.tpe:
                case JavaArrayType(elem): elem
                case _:
                    report.error(em"JavaSeqArray with type {av.tpe} reached backend: {av}", ctx.source.atSpan(av.span))
                    UnspecifiedErrorType

            lineNumber(av)
            genArray(av.elems, tpt)

        private def genArray(elems: List[Tree], elemType: Type)(using Context): BType =
            val elmKind = bTypeLoader.bTypeFromType(elemType)
            val generatedType = ArrayBType(elmKind)
            bc.iconst(elems.length)
            bc.newarray(elmKind)
            # during the genLoad below, there is the result, its dup, and the index
            stack.push(generatedType)
            stack.push(generatedType)
            stack.push(INT)
            var i := 0
            var rest := elems
            while (not rest.isEmpty):
                bc.dup(generatedType)
                bc.iconst(i)
                genLoad(rest.head, elmKind)
                bc.astore(elmKind)
                rest := rest.tail
                i := i + 1
            stack.pop(3)
            generatedType

        #[ A Match node contains one or more case clauses, each case clause lists one or more
         * Int/String values to use as keys, and a code block. The exception is the "default" case
         * clause which doesn't list any key (there is exactly one of these per match).
        ]#
        private def emitThrowMatchError(pos: Positioned)(using Context): Unit =
            bc.newobj("scala/MatchError")
            bc.dup(bTypes.ObjectRef)
            bc.nullconst()
            bc.invokespecial("scala/MatchError", "<init>", "(Ljava/lang/Object;)V", False, pos)
            bc.throwex()

        # Used as threshold above which a tableswitch bytecode instruction is preferred over a lookupswitch.
        # There's a space tradeoff between these multi-branch instructions (details in the JVM spec).
        # The particular value in use for `MIN_SWITCH_DENSITY` reflects a heuristic.
        private val MIN_SWITCH_DENSITY = 0.7

        private def genMatchTo(tree: Match, expectedType: BType, dest: LoadDestination)(using Context): BType =
            match tree:
            case Match(selector, cases):
                lineNumber(tree)
                val (generatedType, postMatch, postMatchDest) =
                    if dest == LoadDestination.FallThrough:
                        val postMatch = new asm.Label
                        (tpeTK(tree), postMatch, LoadDestination.Jump(postMatch, stack.recordSize()))
                    else: (expectedType, None, dest)
                # Only two possible selector types exist in `Match` trees at this point: Int and String
                if (tpeTK(selector) == INT):
                    #[ On a first pass over the case clauses, we flatten the keys and their
                     * targets (the latter represented with asm.Labels). That representation
                     * allows JCodeMethodV to emit a lookupswitch or a tableswitch.
                     *
                     * On a second pass, we emit the switch blocks, one for each different target.
                    ]#

                    var flatKeysAndTargets: List[(Int, asm.Label)] := Nil
                    var default: asm.Label | Null := None
                    var switchBlocks: List[(asm.Label, Tree)] := Nil
                    genLoad(selector, INT)
                    # collect switch blocks and their keys, but don't emit yet any switch-block.
                    for CaseDef(pat, guard, body) as caze in cases:
                        assert(guard == tpd.EmptyTree, guard)
                        val switchBlockPoint = new asm.Label
                        switchBlocks ::= (switchBlockPoint, body)
                        match pat:
                        case Literal(value): flatKeysAndTargets ::= (value.intValue, switchBlockPoint)
                        case Ident(nme.WILDCARD):
                            assert(default == None, s"multiple default targets in a Match node, at {tree.span}")
                            default := switchBlockPoint
                        case Alternative(alts):
                            alts.foreach:
                                case Literal(value): flatKeysAndTargets ::= (value.intValue, switchBlockPoint)
                                case _:
                                    raise:
                                        new AssertionError(s"Invalid alternative in alternative pattern in Match node: {tree} at: {tree.span}")
                        case _: raise new AssertionError(s"Invalid pattern in Match node: {tree} at: {tree.span}")
                    val hasDefault = default != None
                    if not hasDefault: default := new asm.Label
                    bc.emitSWITCH(flatKeysAndTargets, default.nn, MIN_SWITCH_DENSITY)
                    # emit switch-blocks.
                    for sb in switchBlocks.reverse:
                        val (caseLabel, caseBody) = sb
                        markProgramPoint(caseLabel)
                        genLoadTo(caseBody, generatedType, postMatchDest)
                    if not hasDefault:
                        markProgramPoint(default.nn)
                        emitThrowMatchError(tree)
                else:
                    #[ Since the JVM doesn't have a way to switch on a string, we  switch
                     * on the `hashCode` of the string then do an `equals` check (with a
                     * possible second set of jumps if blocks can be reach from multiple
                     * string alternatives).
                     *
                     * This mirrors the way that Java compiles `switch` on Strings.
                    ]#

                    var default: asm.Label | Null := None
                    var indirectBlocks: List[(asm.Label, Tree | Null)] := Nil
                    # Cases grouped by their hashCode
                    val casesByHash = SortedMap.empty[Int, List[(String, Either[asm.Label, Tree])]]
                    for CaseDef(pat, guard, body) as caze in cases:
                        assert(guard == tpd.EmptyTree, guard)
                        match pat:
                        case Literal(value):
                            val strValue = value.stringValue
                            casesByHash.updateWith(strValue.`##`): existingCasesOpt =>
                                val newCase = (strValue, Right(body))
                                Some(newCase :: existingCasesOpt.getOrElse(Nil))
                        case Ident(nme.WILDCARD):
                            assert(default == None, s"multiple default targets in a Match node, at {tree.span}")
                            default := new asm.Label
                            indirectBlocks ::= (default.nn, body)
                        case Alternative(alts):
                            # We need an extra basic block since multiple strings can lead to this code
                            val indirectCaseGroupLabel = new asm.Label
                            indirectBlocks ::= (indirectCaseGroupLabel, body)
                            alts.foreach:
                                case Literal(value):
                                    val strValue = value.stringValue
                                    casesByHash.updateWith(strValue.`##`): existingCasesOpt =>
                                        val newCase = (strValue, Left(indirectCaseGroupLabel))
                                        Some(newCase :: existingCasesOpt.getOrElse(Nil))
                                case _:
                                    raise:
                                        new AssertionError(s"Invalid alternative in alternative pattern in Match node: {tree} at: {tree.span}")
                        case _: raise new AssertionError(s"Invalid pattern in Match node: {tree} at: {tree.span}")
                    # Organize the hashCode options into switch cases
                    var flatKeysAndTargets: List[(Int, asm.Label)] := Nil
                    var hashBlocks: List[(asm.Label, List[(String, Either[asm.Label, Tree])])] := Nil
                    for (hashValue, hashCases) in casesByHash:
                        val switchBlockPoint = new asm.Label
                        hashBlocks ::= (switchBlockPoint, hashCases)
                        flatKeysAndTargets ::= (hashValue, switchBlockPoint)
                    val hasDefault = default != None
                    if not hasDefault:
                        default := new asm.Label
                        indirectBlocks ::= (default.nn, None)
                    # Push the hashCode of the string (or `0` it is `null`) onto the stack and switch on it
                    genLoadIfTo(
                        If(tree.selector.select(defn.Any_==).appliedTo(nullLiteral), Literal(Constant(0)), tree.selector.select(defn.Any_hashCode).appliedToNone),
                        INT,
                        LoadDestination.FallThrough
                    )
                    bc.emitSWITCH(flatKeysAndTargets, default.nn, MIN_SWITCH_DENSITY)
                    # emit blocks for each hash case
                    for (hashLabel, caseAlternatives) in hashBlocks.reverse:
                        markProgramPoint(hashLabel)
                        for (caseString, indirectLblOrBody) in caseAlternatives:
                            val comparison = if (caseString == None): defn.Any_== else: defn.Any_equals
                            val condp = Literal(Constant(caseString)).select(defn.Any_==).appliedTo(tree.selector)
                            val keepGoing = new asm.Label
                            match indirectLblOrBody:
                            case Left(jump): genCond(condp, jump, keepGoing, targetIfNoJump = keepGoing)
                            case Right(caseBody):
                                val thisCaseMatches = new asm.Label
                                genCond(condp, thisCaseMatches, keepGoing, targetIfNoJump = thisCaseMatches)
                                markProgramPoint(thisCaseMatches)
                                genLoadTo(caseBody, generatedType, postMatchDest)
                            markProgramPoint(keepGoing)
                        bc.goTo(default.nn)
                    # emit blocks for common patterns
                    for (caseLabel, caseBody) in indirectBlocks.reverse:
                        markProgramPoint(caseLabel)
                        if caseBody == None: emitThrowMatchError(tree)
                        else: genLoadTo(caseBody, generatedType, postMatchDest)
                if postMatch != None: markProgramPoint(postMatch)
                generatedType

        def genBlockTo(tree: Block, expectedType: BType, dest: LoadDestination)(using Context): Unit =
            match tree:
            case Block(stats, expr):
                val savedScope = varsInScope
                varsInScope := Nil
                stats `foreach` genStat
                genLoadTo(expr, expectedType, dest)
                emitLocalVarScopes()
                varsInScope := savedScope

        def emitLocalVarScopes(): Unit =
            """ Add entries to the `LocalVariableTable` JVM attribute for all the vars in
                `varsInScope`, ending at the current program point.
            """
            if (emitVars):
                val end = currProgramPoint()
                for (sym, start) in varsInScope.nn.reverse: emitLocalVarScope(sym, start, end)
        end emitLocalVarScopes

        def adapt(`from`: BType | Null, to: BType)(using Context): Unit =
            if (`from` == None or `from`.isNull):
                #[ After loading an expression of type `scala.runtime.Null$`, introduce POP; ACONST_NULL.
                 * This is required to pass the verifier: in Scala's type system, Null conforms to any
                 * reference type. In bytecode, the type Null is represented by scala.runtime.Null$, which
                 * is not a subtype of all reference types. Example:
                 *
                 *   def nl: Null = null // in bytecode, nl has return type scala.runtime.Null$
                 *   val a: String = nl  // OK for Scala but not for the JVM, scala.runtime.Null$ does not conform to String
                 *
                 * In order to fix the above problem, the value returned by nl is dropped and ACONST_NULL is
                 * inserted instead - after all, an expression of type scala.runtime.Null$ can only be null.
                ]#
                if (lastInsn.getOpcode != asm.Opcodes.ACONST_NULL):
                    bc.drop(bTypes.ObjectRef)
                    if (to != UNIT): emit(asm.Opcodes.ACONST_NULL)
                else if (to == UNIT): bc.drop(bTypes.ObjectRef)
            else if (`from`.isNothing):
                #[ There are two possibilities for from being Nothing: emitting a "throw e" expressions and
                 * loading a (phantom) value of type Nothing.
                 *
                 * The Nothing type in Scala's type system does not exist in the JVM. In bytecode, Nothing
                 * is mapped to scala.runtime.Nothing$. To the JVM, a call to Predef.??? looks like it would
                 * return an object of type Nothing$. We need to do something with that phantom object on
                 * the stack. "Phantom" because it never exists: such methods always throw, but the JVM does
                 * not know that.
                 *
                 * Note: The two verifiers (old: type inference, new: type checking) have different
                 * requirements. Very briefly:
                 *
                 * Old (http://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.10.2.1): at
                 * each program point, no matter what branches were taken to get there
                 *   - Stack is same size and has same typed values
                 *   - Local and stack values need to have consistent types
                 *   - In practice, the old verifier seems to ignore unreachable code and accept any
                 *     instructions after an ATHROW. For example, there can be another ATHROW (without
                 *     loading another throwable first).
                 *
                 * New (http://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.10.1)
                 *   - Requires consistent stack map frames. GenBCode generates stack frames if -target:jvm-1.6
                 *     or higher.
                 *   - In practice: the ASM library computes stack map frames for us (ClassWriter). Emitting
                 *     correct frames after an ATHROW is probably complex, so ASM uses the following strategy:
                 *       - Every time when generating an ATHROW, a new basic block is started.
                 *       - During classfile writing, such basic blocks are found to be dead: no branches go there
                 *       - Eliminating dead code would probably require complex shifts in the output byte buffer
                 *       - But there's an easy solution: replace all code in the dead block with
                 *         `nop; nop; ... nop; athrow`, making sure the bytecode size stays the same
                 *       - The corresponding stack frame can be easily generated: on entering a dead the block,
                 *         the frame requires a single Throwable on the stack.
                 *       - Since there are no branches to the dead block, the frame requirements are never violated.
                 *
                 * To summarize the above: it does matter what we emit after an ATHROW.
                 *
                 * NOW: if we end up here because we emitted a load of a (phantom) value of type Nothing$,
                 * there was no ATHROW emitted. So, we have to make the verifier happy and do something
                 * with that value. Since Nothing$ extends Throwable, the easiest is to just emit an ATHROW.
                 *
                 * If we ended up here because we generated a "throw e" expression, we know the last
                 * emitted instruction was an ATHROW. As explained above, it is OK to emit a second ATHROW,
                 * the verifiers will be happy.
                ]#
                if (lastInsn.getOpcode != asm.Opcodes.ATHROW): emit(asm.Opcodes.ATHROW)
            else if (not `from`.conformsTo(to)):
                match to:
                case UNIT: bc.drop(`from`)
                case _: bc.emitT2T(`from`, to)

        #[ Emit code to Load the qualifier of `tree` on top of the stack. ]#
        def genLoadQualifier(tree: Tree)(using Context): BType =
            lineNumber(tree)
            match tree:
            case DesugaredSelect(qualifier, _): genLoad(qualifier)
            case (t: Ident):
                #[ dotty specific ]# match DesugaredSelect.cached(t):
                case Some(sel): genLoadQualifier(sel)
                case `None`:
                    assert(t.symbol.owner == self.claszSymbol)
                    UNIT
            case _: raise new AssertionError(s"Unknown qualifier {tree}")

        def genLoadArguments(args: List[Tree], btpes: List[BType])(using Context): Unit =
            @tailrec def loop(args: List[Tree], btpes: List[BType]): Unit =
                match args:
                case arg :: args1:
                    match btpes:
                    case btpe :: btpes1:
                        match arg:
                        case Ident(nme.WILDCARD):
                            # It's possible to do this via a macro, but it's not something reasonable.
                            report.error("Cannot use a Java annotation as a value.", arg.srcPos)
                            bc.nullconst()
                        case _: genLoad(arg, btpe)
                        stack.push(btpe)
                        loop(args1, btpes1)
                    case _: ()
                case _: ()

            val savedStackSize = stack.recordSize()
            loop(args, btpes)
            stack.restoreSize(savedStackSize)
        end genLoadArguments

        def genLoadModule(tree: Tree)(using Context): BType =
            val sym = tree.symbol

            val module =
                if not sym.`is`(PackageClass): sym
                else:
                    match sym.info.member(nme.PACKAGE).symbol:
                    case NoSymbol: raise new AssertionError(s"SI-5604: Cannot use package as value: {tree}")
                    case s:
                        raise new AssertionError(s"SI-5604: found package class where package object expected: {tree}")

            lineNumber(tree)
            genLoadModule(module)
            symInfoTK(module)

        def genLoadModule(module: Symbol)(using Context): Unit =
            def inStaticMethod = methSymbol != None and methSymbol.isStaticMember
            if (claszSymbol == module.moduleClass and mnode.name != "readResolve" and not inStaticMethod):
                mnode.visitVarInsn(asm.Opcodes.ALOAD, 0)
            else:
                val mbt = symInfoTK(module).asClassBType
                mnode.visitFieldInsn(  # for nostalgics: toTypeKind(module.tpe).descriptor
                    asm.Opcodes.GETSTATIC,
                    mbt.internalName #[ + "$" ]#,
                    str.MODULE_INSTANCE_FIELD,
                    mbt.descriptor
                )

        def genConversion(`from`: BType, to: BType, cast: Boolean): Unit =
            if (cast): bc.emitT2T(`from`, to)
            else:
                bc.drop(`from`)
                bc.boolconst(`from` == to)

        def genCast(to: RefBType, cast: Boolean): Unit = if cast: bc.checkCast(to) else: bc.isInstance(to)

        #[ Generate coercion denoted by "code" ]#
        def genCoercion(code: Int): BType =
            from ScalaPrimitivesOps import *

            def coercionFrom(code: Int): BType =
                match (code: @switch):
                case B2B | B2C | B2S | B2I | B2L | B2F | B2D: BYTE
                case S2B | S2S | S2C | S2I | S2L | S2F | S2D: SHORT
                case C2B | C2S | C2C | C2I | C2L | C2F | C2D: CHAR
                case I2B | I2S | I2C | I2I | I2L | I2F | I2D: INT
                case L2B | L2S | L2C | L2I | L2L | L2F | L2D: LONG
                case F2B | F2S | F2C | F2I | F2L | F2F | F2D: FLOAT
                case D2B | D2S | D2C | D2I | D2L | D2F | D2D: DOUBLE

            def coercionTo(code: Int): BType =
                match (code: @switch):
                case B2B | C2B | S2B | I2B | L2B | F2B | D2B: BYTE
                case B2C | C2C | S2C | I2C | L2C | F2C | D2C: CHAR
                case B2S | C2S | S2S | I2S | L2S | F2S | D2S: SHORT
                case B2I | C2I | S2I | I2I | L2I | F2I | D2I: INT
                case B2L | C2L | S2L | I2L | L2L | F2L | D2L: LONG
                case B2F | C2F | S2F | I2F | L2F | F2F | D2F: FLOAT
                case B2D | C2D | S2D | I2D | L2D | F2D | D2D: DOUBLE

            val `from` = coercionFrom(code)
            val to = coercionTo(code)
            bc.emitT2T(`from`, to)
            to

        #[ Generate string concatenation
         *
         * use `invokedynamic` with `StringConcatFactory`
        ]#
        def genStringConcat(tree: Tree)(using Context): BType =
            lineNumber(tree)
            match liftStringConcat(tree):
            # Optimization for expressions of the form "" + x
            case List(Literal(Constant("")), arg):
                genLoad(arg, bTypes.ObjectRef)
                genCallMethod(defn.String_valueOf_Object, InvokeStyle.Static)
            case concatenations:
                val concatArguments =
                    concatenations.view.filter:
                        case Literal(Constant("")): False  # empty strings are no-ops in concatenation
                        case _: True
                    .map:
                        case Apply(boxOp, value :: Nil) if Erasure.Boxing.isBox(boxOp.symbol) and boxOp.symbol.denot.owner != defn.UnitModuleClass:
                            # Eliminate boxing of primitive values. Boxing is introduced by erasure because
                            # there's only a single synthetic `+` method "added" to the string class.
                            value
                        case other: other
                    .toList

                #[ `StringConcatFactory#makeConcatWithConstants` accepts max 200 argument slots. If
                 * the string concatenation is longer (unlikely), we spill into multiple calls
                ]#
                val MaxIndySlots = 200
                val TagArg = "\u0001"  # indicates a hole (in the recipe string) for an argument
                val TagConst = "\u0002"  # indicates a hole (in the recipe string) for a constant
                val recipe = new StringBuilder
                val argTypes = Seq.newBuilder[asm.Type]
                val constVals = Seq.newBuilder[String]
                var totalArgSlots := 0
                var countConcats := 1  # ie. 1 + how many times we spilled
                val savedStackSize = stack.recordSize()
                for elem in concatArguments:
                    val tpe = tpeTK(elem)
                    val elemSlots = tpe.size
                    # Unlikely spill case
                    if (totalArgSlots + elemSlots >= MaxIndySlots):
                        stack.restoreSize(savedStackSize)
                        for _ in 0 `until` countConcats: stack.push(bTypes.StringRef)
                        bc.genIndyStringConcat(recipe.toString, argTypes.result(), constVals.result(), bTypes)
                        countConcats += 1
                        totalArgSlots := 0
                        recipe.setLength(0)
                        argTypes.clear()
                        constVals.clear()
                    match elem:
                    case Literal(Constant(s: String)):
                        if (s.contains(TagArg) or s.contains(TagConst)):
                            totalArgSlots += elemSlots
                            recipe.append(TagConst)
                            constVals += s
                        else: recipe.append(s)
                    case other:
                        totalArgSlots += elemSlots
                        recipe.append(TagArg)
                        val tpe = tpeTK(elem)
                        argTypes += tpe.toASMType
                        genLoad(elem, tpe)
                        stack.push(tpe)
                stack.restoreSize(savedStackSize)
                bc.genIndyStringConcat(recipe.toString, argTypes.result(), constVals.result(), bTypes)
                # If we spilled, generate one final concat
                if (countConcats > 1):
                    bc.genIndyStringConcat(
                        TagArg.toString * countConcats,
                        Seq.fill(countConcats)(bTypes.StringRef.toASMType),
                        Seq.empty,
                        bTypes
                    )
            bTypes.StringRef

        private def genCallMethod(method: Symbol, style: InvokeStyle, pos: Positioned | Null = None, specificReceiver: Symbol | Null = None)(using Context): BType =
            """Generate a method invocation. If `specificReceiver != null`, it is used as receiver in the
               invocation instruction, otherwise `method.owner`. A specific receiver class is needed to
               prevent IllegalAccessError in some virtual and super calls (aladdin bug 455, i22628).
            """
            val receiverClass = if specificReceiver == None: method.owner else: specificReceiver
            receiverClass.info  # ensure types the type is up to date; erasure may add lateINTERFACE to traits
            val receiverName = bTypeLoader.classBTypeFromSymbol(receiverClass).internalName
            val jname = method.javaSimpleName
            val bmType = bTypeLoader.methodBTypeFromSymbol(method)
            val mdescr = bmType.descriptor
            val isInterface = isEmittedInterface(receiverClass)
            from InvokeStyle import *
            if (style == Super):
                val ownerBType = bTypeLoader.bTypeFromType(method.owner.info)
                if (isInterface and not method.`is`(JavaDefined)):
                    val staticDesc = MethodBType(ownerBType :: bmType.argumentTypes, bmType.returnType).descriptor
                    val staticName = SymbolUtils.traitSuperAccessorName(method)
                    bc.invokestatic(receiverName, staticName, staticDesc, isInterface, pos)
                else:
                    if (isInterface): superCallTargets.add(ownerBType.asClassBType)
                    # invokespecial on non-interfaces is only allowed for the direct superclass,
                    # so we must keep track of the fact we emitted this to ensure the class is a direct superclass
                    bc.invokespecial(receiverName, jname, mdescr, isInterface, pos)
            else:
                match style:
                case Static: bc.invokestatic(receiverName, jname, mdescr, isInterface, pos)
                case Special: bc.invokespecial(receiverName, jname, mdescr, isInterface, pos)
                case Virtual if isInterface: bc.invokeinterface(receiverName, jname, mdescr, pos)
                case Virtual: bc.invokevirtual(receiverName, jname, mdescr, pos)
            bmType.returnType
        # end of genCallMethod()

        #[ Generate the scala ## method. ]#
        def genScalaHash(tree: Tree)(using Context): BType =
            genLoad(tree, bTypes.ObjectRef)
            genCallMethod(NoSymbol, InvokeStyle.Static)  # used to dispatch ## on primitives to ScalaRuntime.hash. Should be implemented by a miniphase

        #[
         * Returns a list of trees that each should be concatenated, from left to right.
         * It turns a chained call like "a".+("b").+("c") into a list of arguments.
        ]#
        def liftStringConcat(tree: Tree)(using Context): List[Tree] =
            match tree:
            case Apply(DesugaredSelect(larg, _), rarg) as tree:
                if primitives.getPrimitive(tree).contains(ScalaPrimitivesOps.CONCAT):
                    liftStringConcat(larg) ::: rarg
                else: tree :: Nil
            case _: tree :: Nil

        #[ Emit code to compare the two top-most stack values using the 'op' operator. ]#
        private def genCJUMP(success: asm.Label, failure: asm.Label, op: TestOp, tk: BType, targetIfNoJump: asm.Label, negated: Boolean = False): Unit =
            if (targetIfNoJump == success):
                genCJUMP(failure, success, op.negate(), tk, targetIfNoJump, negated = not negated)
            else:
                if (tk.isIntSizedType): #[ BOOL, BYTE, CHAR, SHORT, or INT ]# bc.emitIF_ICMP(op, success)
                else if (tk.isRef): #[ REFERENCE(_) | ARRAY(_) ]# bc.emitIF_ACMP(op, success)
                else:
                    def useCmpG =
                        if (negated): op == TestOp.GT or op == TestOp.GE else: op == TestOp.LT or op == TestOp.LE

                    match (tk: @unchecked):
                    case LONG: emit(asm.Opcodes.LCMP)
                    case FLOAT: emit(if (useCmpG): asm.Opcodes.FCMPG else: asm.Opcodes.FCMPL)
                    case DOUBLE: emit(if (useCmpG): asm.Opcodes.DCMPG else: asm.Opcodes.DCMPL)
                    bc.emitIF(op, success)
                if (targetIfNoJump != failure): bc.goTo(failure)

        #[ Emits code to compare (and consume) stack-top and zero using the 'op' operator ]#
        private def genCZJUMP(success: asm.Label, failure: asm.Label, op: TestOp, tk: BType, targetIfNoJump: asm.Label, negated: Boolean = False): Unit =
            if (targetIfNoJump == success):
                genCZJUMP(failure, success, op.negate(), tk, targetIfNoJump, negated = not negated)
            else:
                if (tk.isIntSizedType): #[ BOOL, BYTE, CHAR, SHORT, or INT ]# bc.emitIF(op, success)  # references are only compared with EQ and NE
                else if (tk.isRef):
                    #[ REFERENCE(_) | ARRAY(_) ]# match (op: @unchecked):
                    case TestOp.EQ: bc.emitIFNULL(success)
                    case TestOp.NE: bc.emitIFNONNULL(success)
                else:
                    def useCmpG =
                        if (negated): op == TestOp.GT or op == TestOp.GE else: op == TestOp.LT or op == TestOp.LE

                    match (tk: @unchecked):
                    case LONG:
                        emit(asm.Opcodes.LCONST_0)
                        emit(asm.Opcodes.LCMP)
                    case FLOAT:
                        emit(asm.Opcodes.FCONST_0)
                        emit(if (useCmpG): asm.Opcodes.FCMPG else: asm.Opcodes.FCMPL)
                    case DOUBLE:
                        emit(asm.Opcodes.DCONST_0)
                        emit(if (useCmpG): asm.Opcodes.DCMPG else: asm.Opcodes.DCMPL)
                    bc.emitIF(op, success)
                if (targetIfNoJump != failure): bc.goTo(failure)

        def testOpForPrimitive(primitiveCode: Int) =
            match (primitiveCode: @switch):
            case ScalaPrimitivesOps.ID: TestOp.EQ
            case ScalaPrimitivesOps.NI: TestOp.NE
            case ScalaPrimitivesOps.EQ: TestOp.EQ
            case ScalaPrimitivesOps.NE: TestOp.NE
            case ScalaPrimitivesOps.LT: TestOp.LT
            case ScalaPrimitivesOps.LE: TestOp.LE
            case ScalaPrimitivesOps.GT: TestOp.GT
            case ScalaPrimitivesOps.GE: TestOp.GE

        #[
         * Generate code for conditional expressions.
         * The jump targets success/failure of the test are `then-target` and `else-target` resp.
        ]#
        private def genCond(tree: Tree, success: asm.Label, failure: asm.Label, targetIfNoJump: asm.Label)(using Context): Unit =
            def genComparisonOp(l: Tree, r: Tree, code: Int): Unit =
                val op = testOpForPrimitive(code)

                def isNull(t: Tree): Boolean =
                    match t:
                    case Literal(Constant(None)): True
                    case _: False

                def ifOneIsNull(l: Tree, r: Tree): Tree | Null =
                    if (isNull(l)): r
                    else if (isNull(r)): l
                    else: None

                val nonNullSide = if (ScalaPrimitivesOps.isReferenceEqualityOp(code)): ifOneIsNull(l, r) else: None
                if (nonNullSide != None):
                    # special-case reference (in)equality test for null (null eq x, x eq null)
                    genLoad(nonNullSide, bTypes.ObjectRef)
                    genCZJUMP(success, failure, op, bTypes.ObjectRef, targetIfNoJump)
                else:
                    val tk = tpeTK(l).maxType(tpeTK(r), bTypes.ObjectRef)
                    genLoad(l, tk)
                    stack.push(tk)
                    genLoad(r, tk)
                    stack.pop()
                    genCJUMP(success, failure, op, tk, targetIfNoJump)

            def loadAndTestBoolean() =
                genLoad(tree, BOOL)
                genCZJUMP(success, failure, TestOp.NE, BOOL, targetIfNoJump)

            lineNumber(tree)
            match tree:
            case Apply(fun, args) as tree:
                from ScalaPrimitivesOps import ZNOT, ZAND, ZOR, EQ
                # lhs and rhs of test
                lazy val DesugaredSelect(lhs, _) = (fun: @unchecked)
                val rhs = if (args.isEmpty): tpd.EmptyTree else: args.head  # args.isEmpty only for ZNOT

                def genZandOrZor(`and`: Boolean): Unit =
                    # reaching "keepGoing" indicates the rhs should be evaluated too (ie not short-circuited).
                    val keepGoing = new asm.Label
                    if (`and`): genCond(lhs, keepGoing, failure, targetIfNoJump = keepGoing)
                    else: genCond(lhs, success, keepGoing, targetIfNoJump = keepGoing)
                    markProgramPoint(keepGoing)
                    genCond(rhs, success, failure, targetIfNoJump)

                match primitives.getPrimitive(fun):
                case Some(ZNOT): genCond(lhs, failure, success, targetIfNoJump)
                case Some(ZAND): genZandOrZor(`and` = True)
                case Some(ZOR): genZandOrZor(`and` = False)
                case Some(code) if ScalaPrimitivesOps.isUniversalEqualityOp(code) and tpeTK(lhs).isClass:
                    # rewrite `==` to null tests and `equals`. not needed for arrays (`equals` is reference equality).
                    if (code == EQ): genEqEqPrimitive(lhs, rhs, success, failure, targetIfNoJump)
                    else: genEqEqPrimitive(lhs, rhs, failure, success, targetIfNoJump)
                case Some(code) if ScalaPrimitivesOps.isComparisonOp(code): genComparisonOp(lhs, rhs, code)
                case _: loadAndTestBoolean()
            case Block(stats, expr):
                #[ Push the decision further down the `expr`.
                 * This is particularly effective for the shape of do..while loops.
                ]#
                val savedScope = varsInScope
                varsInScope := Nil
                stats `foreach` genStat
                genCond(expr, success, failure, targetIfNoJump)
                emitLocalVarScopes()
                varsInScope := savedScope
            case If(condp, thenp, elsep):
                val innerSuccess = new asm.Label
                val innerFailure = new asm.Label
                genCond(condp, innerSuccess, innerFailure, targetIfNoJump = innerSuccess)
                markProgramPoint(innerSuccess)
                genCond(thenp, success, failure, targetIfNoJump = innerFailure)
                markProgramPoint(innerFailure)
                genCond(elsep, success, failure, targetIfNoJump)
            case _: loadAndTestBoolean()
        # end of genCond()

        #[
         * Generate the "==" code for object references. It is equivalent of
         * if (l eq null) r eq null else l.equals(r);
         *
         * @param l       left-hand-side  of the '=='
         * @param r       right-hand-side of the '=='
        ]#
        def genEqEqPrimitive(l: Tree, r: Tree, success: asm.Label, failure: asm.Label, targetIfNoJump: asm.Label)(using Context): Unit =
            #[ True if the equality comparison is between values that require the use of the rich equality
             * comparator (scala.runtime.Comparator.equals). This is the case when either side of the
             * comparison might have a run-time type subtype of java.lang.Number or java.lang.Character.
             * When it is statically known that both sides are equal and subtypes of Number of Character,
             * not using the rich equality is possible (their own equals method will do ok.)
            ]#
            val mustUseAnyComparator: Boolean =
                val areSameFinals =
                    l.tpe.typeSymbol.`is`(Final) and r.tpe.typeSymbol.`is`(Final) and (l.tpe =:= r.tpe)

                # todo: remove
                def isMaybeBoxed(sym: Symbol): Boolean =
                    sym == defn.ObjectClass or sym == defn.JavaSerializableClass or sym == defn.ComparableClass or sym.derivesFrom(defn.BoxedNumberClass) or sym.derivesFrom(defn.BoxedCharClass)
                    or sym.derivesFrom(defn.BoxedBooleanClass)

                not areSameFinals and isMaybeBoxed(l.tpe.typeSymbol) and isMaybeBoxed(r.tpe.typeSymbol)

            def isNull(t: Tree): Boolean =
                match t:
                case Literal(Constant(None)): True
                case _: False

            def isNonNullExpr(t: Tree): Boolean =
                t.isInstanceOf[Literal] or ((t.symbol `ne` None) and t.symbol.`is`(Module))

            if (mustUseAnyComparator):
                val equalsMethod: Symbol =
                    if (l.tpe <:< defn.BoxedNumberClass.info):
                        if (r.tpe <:< defn.BoxedNumberClass.info): defn.BoxesRunTimeModule.requiredMethod(nme.equalsNumNum)
                        else if (r.tpe <:< defn.BoxedCharClass.info):
                            defn.BoxesRunTimeModule.requiredMethod(nme.equalsNumChar)
                        else: defn.BoxesRunTimeModule.requiredMethod(nme.equalsNumObject)
                    else: defn.BoxesRunTimeModule_externalEquals

                genLoad(l, bTypes.ObjectRef)
                stack.push(bTypes.ObjectRef)
                genLoad(r, bTypes.ObjectRef)
                stack.pop()
                genCallMethod(equalsMethod, InvokeStyle.Static)
                genCZJUMP(success, failure, TestOp.NE, BOOL, targetIfNoJump)
            else if (isNull(l)):
                # null == expr -> expr eq null
                genLoad(r, bTypes.ObjectRef)
                genCZJUMP(success, failure, TestOp.EQ, bTypes.ObjectRef, targetIfNoJump)
            else if (isNull(r)):
                # expr == null -> expr eq null
                genLoad(l, bTypes.ObjectRef)
                genCZJUMP(success, failure, TestOp.EQ, bTypes.ObjectRef, targetIfNoJump)
            else if (isNonNullExpr(l)):
                # SI-7852 Avoid null check if L is statically non-null.
                genLoad(l, bTypes.ObjectRef)
                stack.push(bTypes.ObjectRef)
                genLoad(r, bTypes.ObjectRef)
                stack.pop()
                genCallMethod(defn.Any_equals, InvokeStyle.Virtual)
                genCZJUMP(success, failure, TestOp.NE, BOOL, targetIfNoJump)
            else:
                # l == r -> Objects.equals(l, r)
                genLoad(l, bTypes.ObjectRef)
                stack.push(bTypes.ObjectRef)
                genLoad(r, bTypes.ObjectRef)
                stack.pop()
                genCallMethod(defn.Objects_equals, InvokeStyle.Static)
                genCZJUMP(success, failure, TestOp.NE, BOOL, targetIfNoJump)

        def genLoadTry(tree: Try)(using Context): BType

        def genInvokeDynamicLambda(lambdaTarget: Symbol, environmentSize: Int, functionalInterface: Symbol)(using Context): BType =
            from java.lang.invoke.LambdaMetafactory import FLAG_BRIDGES, FLAG_SERIALIZABLE
            val generatedType = bTypeLoader.classBTypeFromSymbol(functionalInterface)

            # Lambdas should be serializable if they implement a SAM that extends Serializable or if they
            # implement a scala.Function* class. FunctionXXL is named separately because it lives in
            # scala.runtime, which isFunctionClass does not look in.
            val isSerializable =
                functionalInterface.isSerializable or defn.isFunctionClass(functionalInterface)
                or functionalInterface == defn.FunctionXXLClass

            val isInterface = isEmittedInterface(lambdaTarget.owner)

            val invokeStyle =
                if (lambdaTarget.isStaticMember): asm.Opcodes.H_INVOKESTATIC
                else if (lambdaTarget.`is`(Private) or lambdaTarget.isClassConstructor): asm.Opcodes.H_INVOKESPECIAL
                else if (isInterface): asm.Opcodes.H_INVOKEINTERFACE
                else: asm.Opcodes.H_INVOKEVIRTUAL

            val targetHandle =
                new asm.Handle(
                    invokeStyle,
                    bTypeLoader.classBTypeFromSymbol(lambdaTarget.owner).internalName,
                    lambdaTarget.javaSimpleName,
                    bTypeLoader.methodBTypeFromSymbol(lambdaTarget).descriptor,
                    #[ itf = ]# isInterface
                )

            var (capturedParamsTypes, lambdaParamTypes) :=
                lambdaTarget.info.firstParamTypes.splitAt(environmentSize)
            if (invokeStyle != asm.Opcodes.H_INVOKESTATIC):
                capturedParamsTypes := lambdaTarget.owner.info :: capturedParamsTypes
            val returnUnit = lambdaTarget.info.resultType.typeSymbol == defn.UnitClass
            val functionalInterfaceDesc: String = generatedType.descriptor

            val desc =
                capturedParamsTypes.map(bTypeLoader.bTypeFromType).mkString(("("), "", ")") + functionalInterfaceDesc

            val samMethod =
                atPhase(erasurePhase):
                    val samMethods = toDenot(functionalInterface).info.possibleSamMethods.toList
                    match samMethods:
                    case x :: Nil: x.symbol
                    case Nil:
                        raise:
                            new AssertionError(s"{functionalInterface.show} is not a functional interface. It doesn't have abstract methods")
                    case xs:
                        raise:
                            new AssertionError(s"{functionalInterface.show} is not a functional interface. " + s"It has the following abstract methods: {xs.map(_.name).mkString(", ")}")

            val methodName = samMethod.javaSimpleName
            val samMethodBType = bTypeLoader.methodBTypeFromSymbol(samMethod)
            val samMethodType = samMethodBType.toASMType

            def boxInstantiated(instantiatedType: BType, samType: BType): BType =
                if (not samType.isPrimitive and instantiatedType.isPrimitive):
                    bTypes.boxedClassOfPrimitive(instantiatedType.asPrimitiveBType)
                else: instantiatedType

            # TODO specialization
            val instantiatedMethodBType =
                MethodBType(
                    lambdaParamTypes.map(bTypeLoader.bTypeFromType),
                    boxInstantiated(bTypeLoader.bTypeFromType(lambdaTarget.info.resultType), samMethodBType.returnType)
                )

            val instantiatedMethodType = instantiatedMethodBType.toASMType
            # scala/bug#10334: make sure that a lambda object for `T => U` has a method `apply(T)U`, not only the `(Object)Object`
            # version. Using the lambda a structural type `{def apply(t: T): U}` causes a reflective lookup for this method.
            val needsGenericBridge = samMethodType != instantiatedMethodType
            val bridgeMethods = atPhase(erasurePhase)(samMethod.allOverriddenSymbols.toList)

            val overriddenMethodTypes =
                bridgeMethods.map(b => bTypeLoader.methodBTypeFromSymbol(b).toASMType).filterNot(_ == samMethodType).distinct

            # any methods which `samMethod` overrides need bridges made for them
            # this is done automatically during erasure for classes we generate, but LMF needs to have them explicitly mentioned
            # so we have to compute them at this relatively late point.
            val bridgeTypes =
                if (needsGenericBridge and not overriddenMethodTypes.contains(instantiatedMethodType)):
                    instantiatedMethodType :: overriddenMethodTypes
                else: overriddenMethodTypes

            val needsBridges = bridgeTypes.nonEmpty
            def flagIf(b: Boolean, flag: Int): Int = if (b): flag else: 0
            val flags = flagIf(isSerializable, FLAG_SERIALIZABLE) | flagIf(needsBridges, FLAG_BRIDGES)
            val bsmArgs0 = Seq(samMethodType, targetHandle, instantiatedMethodType)
            val bsmArgs1 = if (flags != 0): Seq(Int.box(flags)) else: Seq.empty
            val bsmArgs2 = if needsBridges: bridgeTypes.length +: bridgeTypes else: Seq.empty
            val bsmArgs = bsmArgs0 ++ bsmArgs1 ++ bsmArgs2
            if flags == 0:
                bc.invokedynamic(methodName, desc, bTypes.jliLambdaMetaFactoryMetafactoryHandle, bsmArgs)
            else:
                # altMetafactory required to be able to pass the flags and additional arguments if needed
                bc.invokedynamic(methodName, desc, bTypes.jliLambdaMetaFactoryAltMetafactoryHandle, bsmArgs)
                # collect serializable lambdas
                if isSerializable: serializableLambdas ::= targetHandle
            generatedType

    private def isEmittedInterface(sym: Symbol)(using Context): Boolean =
        """ Does this symbol actually correspond to an interface that will be emitted?
            In the backend, this should be preferred over `isInterface` because it
            also returns true for the symbols of the fake companion objects we
            create for Java-defined classes as well as for Java annotations
            which we represent as classes.
        """
        sym.`is`(Trait)
        or sym.`is`(JavaDefined) and (toDenot(sym).isAnnotation or sym.`is`(ModuleClass) and (sym.companionClass.`is`(PureInterface)) or sym.companionClass.`is`(Trait))
