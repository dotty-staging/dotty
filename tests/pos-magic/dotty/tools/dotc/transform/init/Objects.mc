# package dotty.tools.dotc
# package transform
# package init
from .core import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .Denotations import Denotation
from .StdNames import *
from .Names import TermName
from .NameKinds import OuterSelectName
from .NameKinds import SuperAccessorName
from .Decorators import *
from .ast.tpd import *
from .util import SourcePosition, NoSourcePosition
from .config.Printers import init as printer
from .reporting import StoreReporter
from .reporting import trace as log
from .reporting.trace import force as forcelog
from .typer.Applications import *
from .Errors import *
from .Trace import *
from .Util import *
from scala.collection.immutable import ListSet
from scala.collection import mutable
from scala.annotation import tailrec
from scala.annotation import constructorOnly
from .dotty.tools.dotc.core.Flags import AbstractOrTrait
from .dotty.tools.dotc.util import SrcPos

open class Objects(using Context @constructorOnly):
    """ Check initialization safety of static objects

        The problem is illustrated by the example below:

            class Foo(val opposite: Foo)
            case object A extends Foo(B)     // A -> B
            case object B extends Foo(A)     // B -> A

        In the code above, the initialization of object `A` depends on `B` and vice versa. There is no
        correct way to initialize the code above. The current checker issues a warning for the code
        above.

        At the high-level, the analysis has the following characteristics:

        1. The check enforces the principle of "initialization-time irrelevance", which means that the
           time when an object is initialized should not change program semantics. For that purpose, it
           enforces the following rule:

               The initialization of a static object should not directly or indirectly read or write
               mutable state of another static object.

           This principle not only put initialization of static objects on a solid foundation, but also
           avoids whole-program analysis.

        2. It is inter-procedural and flow-sensitive.

        3. The check is modular in the sense that each object is checked separately and there is no
           whole-program analysis. However, the check is not modular in terms of project boundaries.
    """
    open val immutableHashSetNode: Symbol = requiredClass("scala.collection.immutable.SetNode")

    # TODO: this should really be an annotation on the rhs of the field initializer rather than the field itself.
    open val SetNode_EmptySetNode: Symbol =
        Denotations.staticRef("scala.collection.immutable.SetNode.EmptySetNode".toTermName).symbol

    open val immutableHashSet: Symbol = requiredModule("scala.collection.immutable.HashSet")

    open val HashSet_EmptySet: Symbol =
        Denotations.staticRef("scala.collection.immutable.HashSet.EmptySet".toTermName).symbol

    open val immutableVector: Symbol = requiredModule("scala.collection.immutable.Vector")
    open val Vector_EmptyIterator: Symbol = immutableVector.requiredValue("emptyIterator")
    open val immutableMapNode: Symbol = requiredModule("scala.collection.immutable.MapNode")
    open val MapNode_EmptyMapNode: Symbol = immutableMapNode.requiredValue("EmptyMapNode")
    open val immutableHashMap: Symbol = requiredModule("scala.collection.immutable.HashMap")
    open val HashMap_EmptyMap: Symbol = immutableHashMap.requiredValue("EmptyMap")
    open val ManifestFactory_ObjectTYPE = defn.ManifestFactoryModule.requiredValue("ObjectTYPE")
    open val ManifestFactory_NothingTYPE = defn.ManifestFactoryModule.requiredValue("NothingTYPE")
    open val ManifestFactory_NullTYPE = defn.ManifestFactoryModule.requiredValue("NullTYPE")

    open val allowList: Set[Symbol] =
        Set(
            SetNode_EmptySetNode,
            HashSet_EmptySet,
            Vector_EmptyIterator,
            MapNode_EmptyMapNode,
            HashMap_EmptyMap,
            ManifestFactory_ObjectTYPE,
            ManifestFactory_NothingTYPE,
            ManifestFactory_NullTYPE
        )

    open val BestEffort: Boolean = True
    """Whether the analysis work in best-effort mode in contrast to aggressive mode.

       - In best-effort mode, the analysis tries to be fast, useful and unobtrusive.
       - In the aggressive mode, the analysis tries to be sound and verbose by spending more check time.

       In both mode, there is a worst-case guarantee based on a quota on the
       number of method calls in initializing a global object.

       We use a patch to set `BestEffort` to `false` in testing community projects.
    """

    open class OutOfQuotaException(count: Int) extends Exception
    """ The analysis has run out of quota"""

    open def checkCost(count: Int): Unit =
        if count > 500 and BestEffort or count > 2000 and not BestEffort:
            raise new OutOfQuotaException(count)

    # ----------------------------- abstract domain -----------------------------

    sealed trait Value:
        """ Syntax for the data structure abstraction used in abstract domain:

           ve ::= ObjectRef(class)                                             // global object
                | InstanceRef(class, ownerObject, ctor, regions)               // instance of a class
                | ArrayRef(ownerObject, regions)                               // represents values of native array class in Array.scala
                | Fun(code, thisV, scope)                                      // value elements that can be contained in ValueSet
                | SafeValue                                                    // values on which method calls and field accesses won't cause warnings. Int, String, etc.
                | UnknownValue                                                 // values whose source are unknown at compile time
           vs ::= ValueSet(Set(ve))                                            // set of abstract values
           Value ::= ve | vs | Package
           Ref ::= ObjectRef | InstanceRef | ArrayRef                          // values that represent a reference to some (global or instance) object
           RefSet ::= Set(ref)                                                 // set of refs
           Bottom ::= RefSet(Empty)                                            // unreachable code
           ThisValue ::= Ref | RefSet                                          // possible values for 'this'
           EnvRef(tree, ownerObject)                                           // represents environments for evaluating methods, functions, or lazy/by-name values
           EnvSet ::= Set(EnvRef)
           InstanceBody ::= (valsMap: Map[Symbol, Value],
                             outersMap: Map[ClassSymbol, Value],
                             outerEnv: EnvSet)                                 // represents combined information of all instances represented by a ref
           Heap ::= Ref -> InstanceBody                                        // heap is mutable
           EnvBody ::= (valsMap: Map[Symbol, Value],
                        thisV: Value,
                        outerEnv: EnvSet)                                      // represents combined information of all instances represented by an env
           EnvMap ::= EnvRef -> EnvBody
           Scope ::= Ref | EnvRef
           Config ::= (thisV: Value, scope: Scope, Heap, EnvMap)
           Cache ::= Config -> (Heap, EnvMap)

           regions ::= List(sourcePosition)
        """
        def show(using Context): String

    sealed trait ValueElement extends Value
    """ ValueElement are elements that can be contained in a ValueSet"""

    sealed abstract class Scope(using trace: Trace):  # TODO: rename it to reflect that it is key to the heap
        """Represents the possible values of the current enclosing scope when evaluating an expression"""
        def getTrace: Trace = trace
        def isRef = self.isInstanceOf[Ref]
        def isEnv = self.isInstanceOf[Env.EnvRef]
        def asRef: Ref = self.asInstanceOf[Ref]
        def asEnv: Env.EnvRef = self.asInstanceOf[Env.EnvRef]
        def owner: ClassSymbol
        def show(using Context): String
    end Scope

    sealed abstract class Ref(using Trace) extends Scope, ValueElement:
        def klass: ClassSymbol
        def isObjectRef: Boolean = self.isInstanceOf[ObjectRef]
        def asObjectRef: ObjectRef = self.asInstanceOf[ObjectRef]
        def valValue(sym: Symbol)(using Heap.MutableData): Value = Heap.readVal(self, sym)
        def varValue(sym: Symbol)(using Heap.MutableData): Value = Heap.readVal(self, sym)
        def hasVal(sym: Symbol)(using Heap.MutableData): Boolean = Heap.containsVal(self, sym)
        def hasVar(sym: Symbol)(using Heap.MutableData): Boolean = Heap.containsVal(self, sym)

        def initVal(field: Symbol, value: Value)(using Context, Heap.MutableData) =
            log("Initialize " + field.show + " = " + value + " for " + self, printer):
                assert(not field.`is`(Flags.Mutable), "Field is mutable: " + field.show)
                Heap.writeJoinVal(self, field, value)

        def initVar(field: Symbol, value: Value)(using Context, Heap.MutableData) =
            log("Initialize " + field.show + " = " + value + " for " + self, printer):
                assert(field.`is`(Flags.Mutable), "Field is not mutable: " + field.show)
                Heap.writeJoinVal(self, field, value)

        def initOuter(sym: Symbol, outers: Value)(using Context, Heap.MutableData) =
            log("Initialize outer " + sym.show + " = " + outers + " for " + self, printer):
                Heap.writeJoinOuter(self, sym, outers)

        def initOuterEnv(outerEnvs: Env.EnvSet)(using Context, Heap.MutableData) =
            Heap.writeJoinOuterEnv(self, outerEnvs)

        def outerValue(sym: Symbol)(using Heap.MutableData): Value = Heap.readOuter(self, sym)

        def hasOuter(classSymbol: Symbol)(using Heap.MutableData): Boolean =
            Heap.hasOuter(self, classSymbol)

        def outer(using Heap.MutableData): Value = self.outerValue(klass)
        def outerEnv(using Heap.MutableData): Env.EnvSet = Heap.readOuterEnv(self)
    end Ref

    case class ObjectRef #[private]# (klass: ClassSymbol)(using Trace) extends Ref:
        """ A reference to a static object

            Invariant: The reference itself should not contain any state

            Rationale: There can be multiple references to the same object. They must
            share the same state.
        """
        def isAfterSuperCall(using Heap.MutableData) =
            """ Use the special outer to denote whether the super constructor of the
                object has been called or not.
            """
            self.hasOuter(klass.sourceModule)

        def setAfterSuperCall()(using Heap.MutableData): Unit = self.initOuter(klass.sourceModule, Bottom)
        def owner = klass
        def show(using Context) = "ObjectRef(" + klass.show + ")"

    object ObjectRef:
        private def apply(klass: ClassSymbol)(using Trace): ObjectRef = new ObjectRef(klass)

        def apply(klass: ClassSymbol)(using Context, Heap.MutableData, Trace): ObjectRef =
            obj = new ObjectRef(klass)
            obj.initOuter(klass, Bottom)
            obj.initOuterEnv(Env.NoEnv)
            obj

    case class InstanceRef #[private]# (klass: ClassSymbol, owner: ClassSymbol, ctor: Symbol, regions: Regions.Data)(using Trace) extends Ref:
        """Represents values that are instances of the specified class.

           Note that the 2nd parameter block does not take part in the definition of equality.
        """
        def show(using Context) =
            "InstanceRef(" + klass.show + ", ctor = " + ctor.show + ", owner = " + owner + ")"

    object InstanceRef:
        private def apply(klass: ClassSymbol, owner: ClassSymbol, ctor: Symbol, regions: Regions.Data)(using Trace): InstanceRef =
            new InstanceRef(klass, owner, ctor, regions)

        def apply(klass: ClassSymbol, outer: Value, outerEnv: Env.EnvSet, ctor: Symbol)(using Context, Heap.MutableData, State.Data, Regions.Data, Trace): InstanceRef =
            owner = State.currentObject
            instance = new InstanceRef(klass, owner, ctor, summon[Regions.Data])
            instance.initOuter(klass, outer)
            instance.initOuterEnv(outerEnv)
            instance

    case class ArrayRef #[private]# (owner: ClassSymbol, regions: Regions.Data)(using Trace) extends Ref:
        """Represents arrays.

           Note that the 2nd parameter block does not take part in the definition of equality.

           Different arrays are distinguished by the context. Currently the default context is the static
           object whose initialization triggers the creation of the array.

           In the future, it is possible that we introduce a mechanism for end-users to mark the context.

           @param owner The static object whose initialization creates the array.
        """
        val elementSymbol = defn.ArrayConstructor
        def klass: ClassSymbol = defn.ArrayClass
        def show(using Context) = "ArrayRef(owner = " + owner.show + ")"
        def readElement(using Heap.MutableData) = valValue(elementSymbol)

        def writeElement(value: Value)(using Heap.MutableData) =
            Heap.writeJoinVal(self, elementSymbol, value)

    object ArrayRef:
        private def apply(owner: ClassSymbol, regions: Regions.Data)(using Trace): ArrayRef =
            new ArrayRef(owner, regions)

        def apply(owner: ClassSymbol, regions: Regions.Data)(using Context, Trace, Heap.MutableData): ArrayRef =
            arr = new ArrayRef(owner, regions)
            arr.initVal(arr.elementSymbol, Bottom)
            arr.initOuter(arr.klass, Bottom)
            arr.initOuterEnv(Env.NoEnv)
            arr

    case class Fun(code: Tree, thisV: ThisValue, klass: ClassSymbol, scope: Scope) extends ValueElement:
        """Represents a lambda expression
           @param klass The enclosing class of the anonymous function's creation site
        """
        def show(using Context) = "Fun(" + code.show + ", " + scope.show + ", " + klass.show + ")"

    case class SafeValue(typeSymbol: Symbol) extends ValueElement:
        """Represents common base values like Int, String, etc.
           Assumption: all field initializers and methods calls on such values should not trigger initialization of global objects
           or read/write mutable fields
        """
        assert(
            SafeValue.safeTypeSymbols.contains(typeSymbol),
            "Invalid creation of SafeValue! Type = " + typeSymbol
        )
        def show(using Context): String = "SafeValue of " + typeSymbol.show

    object SafeValue:
        val safeTypeSymbols =
            defn.StringClass :: (defn.ScalaNumericValueTypeList ++ List(defn.UnitType, defn.BooleanType, defn.NullType, defn.ClassClass.typeRef)).map(_.symbol)

        def getSafeTypeSymbol(tpe: Type): Option[Symbol] =
            baseType = if tpe.isInstanceOf[AppliedType]: tpe.asInstanceOf[AppliedType].underlying else: tpe
            if baseType.isInstanceOf[TypeRef]:
                typeRef = baseType.asInstanceOf[TypeRef]
                typeSymbol = typeRef.symbol
                typeAlias = typeRef.translucentSuperType
                if safeTypeSymbols.contains(typeSymbol): Some(typeSymbol)
                else if typeAlias.isInstanceOf[TypeRef] and typeAlias.asInstanceOf[TypeRef].symbol == defn.StringClass:
                    # Special case, type scala.Predef.String = java.lang.String
                    Some(defn.StringClass)
                else: `None`
            else: `None`

        def apply(tpe: Type): SafeValue =
            # tpe could be a AppliedType(java.lang.Class, T)
            typeSymbol = getSafeTypeSymbol(tpe)
            assert(typeSymbol.isDefined, "Invalid creation of SafeValue with type " + tpe)
            new SafeValue(typeSymbol.get)

    case object UnknownValue extends ValueElement:
        """ Represents values unknown to the checker, such as values loaded without source"""
        def show(using Context): String = "UnknownValue"

    case class ValueSet(values: Set[ValueElement]) extends Value:
        """Represents a set of values

           It comes from `if` expressions.
        """
        def show(using Context) = values.map(_.show).mkString("[", ",", "]")
        def isRefSet = self.isInstanceOf[RefSet]

    open class RefSet(open val refs: Set[Ref]) extends ValueSet(refs.asInstanceOf[Set[ValueElement]]):
        """Represents a set of Refs. The `equals` method inherits from `ValueSet`,
           so no more fields should be added to `RefSet`
        """
        open def joinOuters(sym: ClassSymbol)(using Heap.MutableData): ThisValue =
            refs.map(_.outerValue(sym)).join.asInstanceOf[ThisValue]

        open def joinOuterEnvs(using Heap.MutableData): Env.EnvSet = refs.map(_.outerEnv).join

    case class Package(packageModuleClass: ClassSymbol) extends Value:  # TODO: try to remove packages
        def show(using Context): String = "Package(" + packageModuleClass.show + ")"

    object Package:
        def apply(packageSym: Symbol): Package =
            assert(packageSym.`is`(Flags.Package), "Invalid symbol to create Package!")
            Package(packageSym.moduleClass.asClass)

    open val Bottom = new RefSet(Set.empty)

    type ThisValue = Ref | RefSet
    """ Possible types for 'this'"""

    object State:
        """ Checking state"""
        open class Data:
            # objects under check
            private[State] val checkingObjects = new mutable.ArrayBuffer[ObjectRef]
            private[State] val checkedObjects = new mutable.ArrayBuffer[ObjectRef]
            private[State] val pendingTraces = new mutable.ArrayBuffer[Trace]

            private[State] val checkingCosts = new mutable.ArrayBuffer[Int]
            """ It records how many calls have being analyzed for the current object under check"""

            private[State] val quotaExhaustedObjects = new mutable.ArrayBuffer[ObjectRef]

            open def addChecking(obj: ObjectRef): Unit =
                self.checkingObjects += obj
                self.checkingCosts += 0

            open def popChecking(): Unit =
                index = self.checkingObjects.size - 1
                checkingObjects.remove(index)
                checkingCosts.remove(index)

            open def addChecked(obj: ObjectRef): Unit = self.checkedObjects += obj
            open def addQuotaExhausted(obj: ObjectRef): Unit = self.quotaExhaustedObjects += obj
        end Data

        def currentObject(using data: Data): ClassSymbol = data.checkingObjects.last.klass

        def recordCall()(using data: Data): Unit =
            lastIndex = data.checkingCosts.size - 1
            callCount = data.checkingCosts(lastIndex) + 1
            data.checkingCosts(lastIndex) := callCount
            checkCost(callCount)

        def isQuotaExhausted(obj: ObjectRef)(using data: Data): Boolean =
            data.quotaExhaustedObjects.contains(obj)

        private def doCheckObject(classSym: ClassSymbol)(using ctx: Context, data: Data, heap: Heap.MutableData, envMap: EnvMap.EnvMapMutableData) =
            tpl = classSym.defTree.asInstanceOf[TypeDef].rhs.asInstanceOf[Template]
            var count := 0
            witness val given_Data: Cache.Data = new Cache.Data

            @tailrec def iterate()(using Context): ObjectRef =
                count += 1
                witness val given_Trace: Trace = Trace.empty.add(classSym.defTree)
                # given Heap.MutableData = Heap.empty
                witness val returns: Returns.Data = Returns.empty()
                witness val regions: Regions.Data = Regions.empty  # explicit name to avoid naming conflict
                obj = ObjectRef(classSym)
                witness val given_Scope: Scope = obj
                log("Iteration " + count):
                    data.addChecking(obj)
                    try: init(tpl, obj, classSym)
                    except OutOfQuotaException:
                        report.warning(
                            "Giving up checking initialization of " + classSym + " due to exhausted budget",
                            classSym.sourcePos
                        )
                        data.addQuotaExhausted(obj)
                        data.addChecked(obj)
                        data.popChecking()
                        return obj
                    assert(
                        data.checkingObjects.last.klass == classSym,
                        "Expect = " + classSym.show + ", found = " + data.checkingObjects.last.klass
                    )
                    data.popChecking()
                hasError = ctx.reporter.pendingMessages.nonEmpty
                if cache.hasChanged and not hasError:
                    if count <= 3:
                        cache.prepareForNextIteration()
                        iterate()
                    else:
                        if not BestEffort:
                            report.warning(
                                "Giving up checking initialization of " + classSym + " due to iteration > = " + count,
                                classSym.sourcePos
                            )
                        data.addChecked(obj)
                        obj
                else:
                    data.addChecked(obj)
                    obj
            end iterate

            reporter = new StoreReporter(ctx.reporter)
            obj = iterate()(using ctx.fresh.setReporter(reporter))
            for warning in reporter.pendingMessages: ctx.reporter.report(warning)
            obj
        end doCheckObject

        def checkObjectAccess(clazz: ClassSymbol)(using data: Data, ctx: Context, pendingTrace: Trace, heap: Heap.MutableData, envMap: EnvMap.EnvMapMutableData): ObjectRef =
            index = data.checkingObjects.indexWhere(_.klass == clazz)
            if index != -1:
                if data.checkingObjects.size - 1 > index:
                    # Only report errors for non-trivial cycles, ignore self cycles.
                    joinedTrace =
                        data.pendingTraces.slice(index + 1, data.checkingObjects.size).foldLeft(pendingTrace): (a, acc) =>
                            acc ++ a

                    callTrace = Trace.buildStacktrace(joinedTrace, "Calling trace:\n")
                    cycle = data.checkingObjects.slice(index, data.checkingObjects.size)
                    pos = clazz.defTree.sourcePos.focus
                    report.warning(
                        "Cyclic initialization: " + cycle.map(_.klass.show).mkString(" -> ") + " -> " + clazz.show + ". " + callTrace,
                        pos
                    )
                data.checkingObjects(index)
            else:
                objOpt = data.checkedObjects.find(_.klass == clazz)
                match objOpt:
                case Some(obj): obj
                case `None`:
                    data.pendingTraces += pendingTrace
                    obj = doCheckObject(clazz)
                    data.pendingTraces.remove(data.pendingTraces.size - 1)
                    obj
        end checkObjectAccess
    end State

    object Env:
        """ Environment for parameters"""
        case class EnvRef(tree: Tree, owner: ClassSymbol)(using Trace) extends Scope:
            """ Represents environments for evaluating methods, functions, or lazy/by-name values
                For methods or closures, `tree` is the DefDef of the method.
                For lazy/by-name values, `tree` is the rhs of the definition or the argument passed to by-name param
            """
            override def equals(that: Any): Boolean =
                that.isInstanceOf[EnvRef] and (that.asInstanceOf[EnvRef].tree `eq` tree)
                and (that.asInstanceOf[EnvRef].owner == owner)

            def show(using Context) = "tree: " + tree.show + "\n" + "owner: " + owner.show
            def valValue(sym: Symbol)(using EnvMap.EnvMapMutableData): Value = EnvMap.readVal(self, sym)
            def varValue(sym: Symbol)(using EnvMap.EnvMapMutableData): Value = EnvMap.readVal(self, sym)
            def hasVal(sym: Symbol)(using EnvMap.EnvMapMutableData): Boolean = EnvMap.containsVal(self, sym)
            def hasVar(sym: Symbol)(using EnvMap.EnvMapMutableData): Boolean = EnvMap.containsVal(self, sym)

            def initVal(field: Symbol, value: Value)(using Context, EnvMap.EnvMapMutableData) =
                log("Initialize " + field.show + " = " + value + " for " + self, printer):
                    assert(not field.`is`(Flags.Mutable), "Field is mutable: " + field.show)
                    EnvMap.writeJoinVal(self, field, value)

            def initVar(field: Symbol, value: Value)(using Context, EnvMap.EnvMapMutableData) =
                log("Initialize " + field.show + " = " + value + " for " + self, printer):
                    assert(field.`is`(Flags.Mutable), "Field is not mutable: " + field.show)
                    EnvMap.writeJoinVal(self, field, value)

            def initThisV(thisV: ThisValue)(using EnvMap.EnvMapMutableData) = EnvMap.writeJoinThisV(self, thisV)

            def initOuterEnvs(outerEnvs: EnvSet)(using EnvMap.EnvMapMutableData) =
                EnvMap.writeJoinOuterEnv(self, outerEnvs)

            def thisV(using EnvMap.EnvMapMutableData): ThisValue = EnvMap.getThisV(self)
            def outerEnvs(using EnvMap.EnvMapMutableData): EnvSet = EnvMap.getOuterEnvs(self)
        end EnvRef

        case class EnvSet(envs: Set[EnvRef]):
            def show(using Context) = envs.map(_.show).mkString("[", ",", "]")

            def lookupSymbol(sym: Symbol)(using EnvMap.EnvMapMutableData): Value =
                envs.map(_.valValue(sym)).join

            def joinThisV(using EnvMap.EnvMapMutableData): ThisValue =
                envs.map(_.thisV).join.asInstanceOf[ThisValue]

            def joinOuterEnvs(using EnvMap.EnvMapMutableData): EnvSet = envs.map(_.outerEnvs).join

        val NoEnv = EnvSet(Set.empty)

        def valValue(x: Symbol)(using env: EnvRef, ctx: Context, trace: Trace, envMap: EnvMap.EnvMapMutableData): Value =
            if env.hasVal(x): env.valValue(x)
            else:
                report.warning(
                    "[Internal error] Value not found " + x.show + "\nenv = " + env.show + ". " + Trace.show,
                    Trace.position
                )
                Bottom

        private[Env] def _of(argMap: Map[Symbol, Value], tree: Tree, thisV: ThisValue, outerEnv: EnvSet)(using State.Data, EnvMap.EnvMapMutableData, Trace): EnvRef =
            """ The method of creating an Env that evaluates `tree`"""
            env = EnvRef(tree, State.currentObject)
            argMap.foreach(env.initVal(_, _))
            env.initThisV(thisV)
            env.initOuterEnvs(outerEnv)
            env

        def ofDefDef(ddef: DefDef, args: List[Value], thisV: ThisValue, outerEnv: EnvSet)(using State.Data, EnvMap.EnvMapMutableData, Trace): EnvRef =
            """Creates an environment that evaluates the body of a method or the body of a closure"""
            params = ddef.termParamss.flatten.map(_.symbol)
            assert(args.size == params.size, "arguments = " + args.size + ", params = " + params.size)
            # assert(ddef.symbol.owner.is(Method) ^ (outerEnv == NoEnv), "ddef.owner = " + ddef.symbol.owner.show + ", outerEnv = " + outerEnv + ", " + ddef.source)
            _of(params.zip(args).toMap, ddef, thisV, outerEnv)

        def ofByName(sym: Symbol, tree: Tree, thisV: ThisValue, outerEnv: EnvSet)(using State.Data, EnvMap.EnvMapMutableData, Trace): EnvRef =
            """Creates an environment that evaluates a lazy val with `tree` as rhs
               or evaluates a by-name parameter where `tree` is the argument tree
            """
            assert((sym.`is`(Flags.Param) and sym.info.isInstanceOf[ExprType]) or sym.`is`(Flags.Lazy))
            _of(Map.empty, tree, thisV, outerEnv)

        private[Env] def resolveEnvRecur(target: Symbol, envSet: EnvSet, bySymbol: Boolean = True): Contextual[Option[EnvSet]] =
            """The main procedure for searching through the outer chain
               @param target The symbol to search for if `bySymbol = true`; otherwise the method symbol of the target environment
               @param envSet The set of scopes as starting point
               @return The scopes that contains symbol `target` or whose method is `target`,
                       and the value for `C.this` where C is the enclosing class of the result scopes
            """
            log("Resolving environment, target = " + target + ", envSet = " + envSet, printer):
                if envSet == Env.NoEnv: `None`
                else:
                    filter =
                        if bySymbol: envSet.envs.filter(_.hasVal(target))
                        else:
                            envSet.envs.filter: env =>
                                env.tree.isInstanceOf[DefDef] and env.tree.asInstanceOf[DefDef].symbol == target

                    assert(
                        filter.isEmpty or filter.size == envSet.envs.size,
                        "Either all scopes or no scopes contain " + target
                    )
                    if (not filter.isEmpty):
                        resultSet = EnvSet(filter)
                        Some(resultSet)
                    else:
                        outerEnvs = envSet.joinOuterEnvs
                        if outerEnvs != NoEnv: #[ Search for the outerEnvs of the current envSet ]# resolveEnvRecur(target, outerEnvs, bySymbol)
                        else:
                            # Search through the outerEnvs of the instances represented by `this`
                            # in case that `target` is in outer methods separated by local class definitions
                            # See `tests/init-global/warn/local-class.scala`
                            thisV = envSet.joinThisV

                            outerEnvsOfThis =
                                match thisV:
                                case (ref: Ref): ref.outerEnv
                                case (refSet: RefSet): refSet.joinOuterEnvs

                            resolveEnvRecur(target, outerEnvsOfThis, bySymbol)

        def setLocalVal(x: Symbol, value: Value)(using scope: Scope, ctx: Context, heap: Heap.MutableData, envMap: EnvMap.EnvMapMutableData): Unit =
            assert(not x.isOneOf(Flags.Param | Flags.Mutable), "Only local immutable variable allowed")
            match scope:
            case (env: EnvRef): env.initVal(x, value)
            case (ref: Ref): ref.initVal(x, value)  # This is possible for match statement in class body.

        def setLocalVar(x: Symbol, value: Value)(using scope: Scope, ctx: Context, heap: Heap.MutableData, envMap: EnvMap.EnvMapMutableData): Unit =
            assert(x.`is`(Flags.Mutable, butNot = Flags.Param), "Only local mutable variable allowed")
            match scope:
            case (env: EnvRef): env.initVar(x, value)
            case (ref: Ref): ref.initVar(x, value)  # This is possible for match statement in class body.

        def resolveEnvByValue(target: Symbol, thisV: ThisValue, scope: Scope): Contextual[Option[EnvSet]] =
            """Resolve the environment by searching for a given symbol.

               Searches for the environment that defines `target`, starting from `env` as the innermost.

               @param target The symbol to search for.
               @param thisV  The value for `this` of the enclosing class where the local variable is referenced.
               @param scope  The scope where the local variable is referenced.

               @return the environment that owns the `target`.
            """
            log("Resolving env by value for " + target.show + ", this = " + thisV.show + ", scope = " + scope.show, printer):
                currentEnv =
                    match scope:
                    case (ref: Ref): ref.outerEnv
                    case (env: Env.EnvRef): EnvSet(Set(env))

                resolveEnvRecur(target, currentEnv)

        def resolveEnvByMethod(enclosing: Symbol, thisV: ThisValue, scope: Scope): Contextual[EnvSet] =
            """Resolve the environment associated by the given method `enclosing`, starting from `env` as the innermost.

               The method could be located in outer scope with intermixed classes between its definition
               site and usage site.

               @param enclosing The method which owns the environment. This method is called to look up the environment
                                owned by the enclosing method of some symbol.
               @param thisV     The value for `this` of the enclosing class where the local variable is referenced.
               @param scope     The scope where the local variable is referenced.

               @return the environment whose symbol == `enclosing`.
            """
            log("Resolving env which corresponds to method " + enclosing.show + ", this = " + thisV.show + ", scope = " + scope.show, printer):
                assert(enclosing.`is`(Flags.Method), "Only method symbols allows, got " + enclosing.show)

                currentEnv =
                    match scope:
                    case (ref: Ref): ref.outerEnv
                    case (env: Env.EnvRef): EnvSet(Set(env))

                result = resolveEnvRecur(enclosing, currentEnv, bySymbol = False)
                assert(not result.isEmpty, "Failed to find environment for " + enclosing + "!")
                result.get

        def withEnv[T](env: EnvRef)(fn: EnvRef ?=> T): T = fn(using env)
    end Env

    object Heap:
        """ Abstract heap for mutable fields"""
        private case class InstanceBody(valsMap: Map[Symbol, Value], outersMap: Map[Symbol, Value], outerEnvs: Env.EnvSet)

        private def emptyInstanceBody(): InstanceBody =
            InstanceBody(valsMap = Map.empty, outersMap = Map.empty, outerEnvs = Env.NoEnv)

        opaque type Data = Map[Ref, InstanceBody]
        """ Immutable heap data used in the cache.

            We need to use structural equivalence so that in different iterations the cache can be effective.

            TODO: speed up equality check for heap.
        """

        open class MutableData(private[Heap] var heap: Data):
            """ Store the heap as a mutable field to avoid threading it through the program."""
            private[Heap] def writeJoinVal(ref: Ref, valSymbol: Symbol, value: Value): Unit =
                match heap.get(ref):
                case `None`:
                    heap := heap.updated(ref, Heap.emptyInstanceBody())
                    writeJoinVal(ref, valSymbol, value)
                case Some(current):
                    newValsMap = current.valsMap.join(valSymbol, value)
                    heap :=
                        heap.updated(
                            ref,
                            new InstanceBody(valsMap = newValsMap, outersMap = current.outersMap, outerEnvs = current.outerEnvs)
                        )

            private[Heap] def writeJoinOuter(ref: Ref, parentSymbol: Symbol, outers: Value): Unit =
                match heap.get(ref):
                case `None`:
                    heap := heap.updated(ref, Heap.emptyInstanceBody())
                    writeJoinOuter(ref, parentSymbol, outers)
                case Some(current):
                    newOutersMap = current.outersMap.join(parentSymbol, outers)
                    heap :=
                        heap.updated(
                            ref,
                            new InstanceBody(valsMap = current.valsMap, outersMap = newOutersMap, outerEnvs = current.outerEnvs)
                        )

            private[Heap] def writeJoinOuterEnv(ref: Ref, outerEnvs: Env.EnvSet): Unit =
                match heap.get(ref):
                case `None`:
                    heap := heap.updated(ref, Heap.emptyInstanceBody())
                    writeJoinOuterEnv(ref, outerEnvs)
                case Some(current):
                    newOuterEnvs = current.outerEnvs.join(outerEnvs)
                    heap :=
                        heap.updated(
                            ref,
                            new InstanceBody(valsMap = current.valsMap, outersMap = current.outersMap, outerEnvs = newOuterEnvs)
                        )
        end MutableData

        def empty: MutableData = new MutableData(Map.empty)
        def contains(ref: Ref)(using mutable: MutableData): Boolean = mutable.heap.contains(ref)

        def containsVal(ref: Ref, value: Symbol)(using mutable: MutableData): Boolean =
            if mutable.heap.contains(ref): mutable.heap(ref).valsMap.contains(value) else: False

        def readVal(ref: Ref, value: Symbol)(using mutable: MutableData): Value =
            mutable.heap(ref).valsMap(value)

        def readOuter(ref: Ref, parent: Symbol)(using mutable: MutableData): Value =
            mutable.heap(ref).outersMap(parent)

        def hasOuter(ref: Ref, parent: Symbol)(using mutable: MutableData): Boolean =
            mutable.heap(ref).outersMap.contains(parent)

        def readOuterEnv(ref: Ref)(using mutable: MutableData): Env.EnvSet = mutable.heap(ref).outerEnvs

        def writeJoinVal(ref: Ref, valSymbol: Symbol, value: Value)(using mutable: MutableData): Unit =
            mutable.writeJoinVal(ref, valSymbol, value)

        def writeJoinOuter(ref: Ref, outer: Symbol, outers: Value)(using mutable: MutableData): Unit =
            mutable.writeJoinOuter(ref, outer, outers)

        def writeJoinOuterEnv(ref: Ref, outerEnvs: Env.EnvSet)(using mutable: MutableData): Unit =
            mutable.writeJoinOuterEnv(ref, outerEnvs)

        def getHeapData()(using mutable: MutableData): Data = mutable.heap
        def setHeap(newHeap: Data)(using mutable: MutableData): Unit = mutable.heap := newHeap
    end Heap

    object EnvMap:
        """ Local environments can be deeply nested, therefore we need `outerEnvs`, which stores the immediate outer environment.
            If the immediate enclosing scope of an environment is a template, then `outerEnvs` is empty in EnvMap.
            We can restore outerEnvs of `this` in the heap.
        """
        private case class EnvBody(valsMap: Map[Symbol, Value], thisV: ThisValue, outerEnvs: Env.EnvSet)

        private def emptyEnvBody(): EnvBody =
            EnvBody(valsMap = Map.empty, thisV = Bottom, outerEnvs = Env.NoEnv)

        opaque type Data = Map[Env.EnvRef, EnvBody]
        """ Immutable env map data used in the cache.

            We need to use structural equivalence so that in different iterations the cache can be effective.
        """

        open class EnvMapMutableData(private[EnvMap] var envMap: Data):
            """ Store the heap as a mutable field to avoid threading it through the program."""
            private[EnvMap] def writeJoinVal(env: Env.EnvRef, valSymbol: Symbol, value: Value): Unit =
                match envMap.get(env):
                case `None`:
                    envMap := envMap.updated(env, EnvMap.emptyEnvBody())
                    writeJoinVal(env, valSymbol, value)
                case Some(current):
                    newValsMap = current.valsMap.join(valSymbol, value)
                    envMap :=
                        envMap.updated(
                            env,
                            new EnvBody(valsMap = newValsMap, thisV = current.thisV, outerEnvs = current.outerEnvs)
                        )

            private[EnvMap] def writeJoinThisV(env: Env.EnvRef, thisV: ThisValue): Unit =
                match envMap.get(env):
                case `None`:
                    envMap := envMap.updated(env, EnvMap.emptyEnvBody())
                    writeJoinThisV(env, thisV)
                case Some(current):
                    newThisV = current.thisV.join(thisV).asInstanceOf[ThisValue]
                    envMap :=
                        envMap.updated(
                            env,
                            new EnvBody(valsMap = current.valsMap, thisV = newThisV, outerEnvs = current.outerEnvs)
                        )

            private[EnvMap] def writeJoinOuterEnv(env: Env.EnvRef, outerEnvs: Env.EnvSet): Unit =
                match envMap.get(env):
                case `None`:
                    envMap := envMap.updated(env, EnvMap.emptyEnvBody())
                    writeJoinOuterEnv(env, outerEnvs)
                case Some(current):
                    newOuterEnvs = current.outerEnvs.join(outerEnvs)
                    envMap :=
                        envMap.updated(
                            env,
                            new EnvBody(valsMap = current.valsMap, thisV = current.thisV, outerEnvs = newOuterEnvs)
                        )
        end EnvMapMutableData

        def empty: EnvMapMutableData = new EnvMapMutableData(Map.empty)

        def contains(env: Env.EnvRef)(using mutable: EnvMapMutableData): Boolean =
            mutable.envMap.contains(env)

        def containsVal(env: Env.EnvRef, value: Symbol)(using mutable: EnvMapMutableData): Boolean =
            if mutable.envMap.contains(env): mutable.envMap(env).valsMap.contains(value) else: False

        def readVal(env: Env.EnvRef, value: Symbol)(using mutable: EnvMapMutableData): Value =
            mutable.envMap(env).valsMap(value)

        def getThisV(env: Env.EnvRef)(using mutable: EnvMapMutableData): ThisValue =
            mutable.envMap(env).thisV

        def getOuterEnvs(env: Env.EnvRef)(using mutable: EnvMapMutableData): Env.EnvSet =
            mutable.envMap(env).outerEnvs

        def writeJoinVal(env: Env.EnvRef, valSymbol: Symbol, value: Value)(using mutable: EnvMapMutableData): Unit =
            mutable.writeJoinVal(env, valSymbol, value)

        def writeJoinThisV(env: Env.EnvRef, thisV: ThisValue)(using mutable: EnvMapMutableData): Unit =
            mutable.writeJoinThisV(env, thisV)

        def writeJoinOuterEnv(env: Env.EnvRef, outerEnvs: Env.EnvSet)(using mutable: EnvMapMutableData): Unit =
            mutable.writeJoinOuterEnv(env, outerEnvs)

        def getEnvMapData()(using mutable: EnvMapMutableData): Data = mutable.envMap
        def setEnvMap(newEnvMap: Data)(using mutable: EnvMapMutableData): Unit = mutable.envMap := newEnvMap
    end EnvMap

    object Cache:
        """ Cache used to terminate the check"""
        case class Config(thisV: Value, scope: Scope, heap: Heap.Data, envMap: EnvMap.Data)
        case class Res(value: Value, heap: Heap.Data, envMap: EnvMap.Data)

        open class Data extends Cache[Config, Res]:
            open def get(thisV: Value, expr: Tree)(using Heap.MutableData, Scope, EnvMap.EnvMapMutableData): Option[Value] =
                config = Config(thisV, summon[Scope], Heap.getHeapData(), EnvMap.getEnvMapData())
                super.get(config, expr).map(_.value)

            open def cachedEval(thisV: ThisValue, expr: Tree, cacheResult: Boolean)(fun: Tree => Value)(using Heap.MutableData, Scope, EnvMap.EnvMapMutableData): Value =
                config = Config(thisV, summon[Scope], Heap.getHeapData(), EnvMap.getEnvMapData())

                result =
                    super.cachedEval(config, expr, cacheResult, default = Res(Bottom, Heap.getHeapData(), EnvMap.getEnvMapData())): expr =>
                        Res(fun(expr), Heap.getHeapData(), EnvMap.getEnvMapData())

                Heap.setHeap(result.heap)
                EnvMap.setEnvMap(result.envMap)
                result.value
    end Cache

    object Regions:
        """Region context for mutable states

           By default, the region context is empty.
        """
        opaque type Data = List[SourcePosition]
        val empty: Data = Nil
        def extend(pos: SourcePosition)(using data: Data): Data = pos :: data
        def exists(pos: SourcePosition)(using data: Data): Boolean = data.indexOf(pos) >= 0
        def show(using data: Data, ctx: Context): String = data.map(_.show).mkString("[", ", ", "]")

    inline def cache(using c: Cache.Data): Cache.Data = c

    object Returns:
        """Handle return statements in methods and non-local returns in functions."""
        private class ReturnData(val method: Symbol, val values: mutable.ArrayBuffer[Value])
        opaque type Data = mutable.ArrayBuffer[ReturnData]
        def empty(): Data = mutable.ArrayBuffer()

        def installHandler(meth: Symbol)(using data: Data): Unit =
            data.addOne(ReturnData(meth, mutable.ArrayBuffer()))

        def popHandler(meth: Symbol)(using data: Data): Value =
            returnData = data.remove(data.size - 1)
            assert(
                returnData.method == meth,
                "Symbol mismatch in return handlers, expect = " + meth + ", found = " + returnData.method
            )
            returnData.values.join

        def handle(meth: Symbol, value: Value)(using data: Data, trace: Trace, ctx: Context): Unit =
            match data.findLast(_.method == meth):
            case Some(returnData): returnData.values.addOne(value)
            case `None`:
                report.warning(
                    "[Internal error] Unhandled return for method " + meth + " in " + meth.owner.show + ". Trace:\n" + Trace.show,
                    Trace.position
                )

    type Contextual[T] = (Context, State.Data, Scope, Cache.Data, Heap.MutableData, EnvMap.EnvMapMutableData, Regions.Data, Returns.Data, Trace) ?=> T
    # --------------------------- domain operations -----------------------------

    case class ArgInfo(value: Value, trace: Trace, tree: Tree)

    trait Join[V]:
        extension (v1: V) def join(v2: V): V

    witness object given_Join_Value extends Join[Value]:
        extension (a: Value):
            def join(b: Value): Value =
                assert(
                    not a.isInstanceOf[Package] and not b.isInstanceOf[Package],
                    "Unexpected join between " + a + " and " + b
                )
                match (a, b):
                case (Bottom, b): b
                case (a, Bottom): a
                # ThisValue join ThisValue => ThisValue
                case (refSet1: RefSet, refSet2: RefSet): new RefSet(refSet1.refs ++ refSet2.refs)
                case (ref: Ref, refSet: RefSet): new RefSet(refSet.refs + ref)
                case (refSet: RefSet, ref: Ref): new RefSet(refSet.refs + ref)
                case (ref1: Ref, ref2: Ref): new RefSet(Set(ref1, ref2))
                case (ValueSet(values1), ValueSet(values2)): ValueSet(values1 ++ values2)
                case (a: ValueElement, ValueSet(values)): ValueSet(values + a)
                case (ValueSet(values), b: ValueElement): ValueSet(values + b)
                case (a: ValueElement, b: ValueElement): ValueSet(Set(a, b))
                case _: Bottom

    extension (a: Value):
        open def remove(b: Value): Value =
            match (a, b):
            case (ValueSet(values1), b: ValueElement): ValueSet(values1 - b)
            case (ValueSet(values1), ValueSet(values2)): ValueSet(values1.removedAll(values2))
            case (a: Ref, b: Ref) if a.equals(b): Bottom
            case (a: SafeValue, b: SafeValue) if a == b: Bottom
            case (a: Package, b: Package) if a == b: Bottom
            case _: a

        open def filterType(tpe: Type)(using Context): Value =
            match tpe:
            case SAMType(_, _) as t if a.isInstanceOf[Fun]: a  # if tpe is SAMType and a is Fun, allow it
            case _:
                baseClasses = tpe.baseClasses
                if baseClasses.isEmpty: a else: filterClass(baseClasses.head)  # could have called ClassSymbol, but it does not handle OrType and AndType

        # Filter the value according to a class symbol, and only leaves the sub-values
        # which could represent an object of the given class
        open def filterClass(sym: Symbol)(using Context): Value =
            if not sym.isClass: a
            else:
                klass = sym.asClass
                match a:
                case UnknownValue: a
                case Package(packageModuleClass):
                    # the typer might mistakenly set the receiver to be a package instead of package object.
                    # See pos/packageObjectStringInterpolator.scala
                    if packageModuleClass == klass or (klass.denot.isPackageObject and klass.owner == packageModuleClass):
                        a
                    else: Bottom
                case (v: SafeValue):
                    if v.typeSymbol.asClass.isSubClass(klass) and v.typeSymbol.asClass != defn.NullClass: a else: Bottom
                case (ref: Ref): if ref.klass.isSubClass(klass): ref else: Bottom
                case ValueSet(values): values.map(v => v.filterClass(klass)).join
                case (fun: Fun):
                    if klass.isOneOf(AbstractOrTrait) and klass.baseClasses.exists(defn.isFunctionClass): fun
                    else: Bottom

    extension (thisV: ThisValue):
        open def toValueSet: ValueSet =
            match thisV:
            case (ref: Ref): ValueSet(Set(ref))
            case (vs: ValueSet): vs

    witness object given_Join_EnvSet extends Join[Env.EnvSet]:
        extension (a: Env.EnvSet) def join(b: Env.EnvSet): Env.EnvSet = Env.EnvSet(a.envs ++ b.envs)

    extension (values: Iterable[Value]) open def join: Value = if values.isEmpty: Bottom else: values.reduce((v1, v2) => v1.join(v2))

    extension (scopes: Iterable[Env.EnvSet]):
        open def join: Env.EnvSet =
            if scopes.isEmpty: Env.NoEnv else: scopes.reduce((s1, s2) => s1.join(s2))

    extension [V: Join](map: Map[Symbol, V]):
        open def join(sym: Symbol, value: V): Map[Symbol, V] =
            if not map.contains(sym): map.updated(sym, value) else: map.updated(sym, map(sym).join(value))

    open def reportWarningForUnknownValue(msg: => String, pos: SrcPos)(using Context): Value =
        if BestEffort: Bottom
        else:
            report.warning(msg, pos)
            UnknownValue

    open def call(value: Value, meth: Symbol, args: List[ArgInfo], receiver: Type, superType: Type, needResolve: Boolean = True): Contextual[Value] =
        """ Handle method calls `e.m(args)`.

           @param value        The value for the receiver.
           @param meth         The symbol of the target method (could be virtual or abstract method).
           @param args         Arguments of the method call (all parameter blocks flatten to a list).
           @param receiver     The type of the receiver.
           @param superType    The type of the super in a super call. NoType for non-super calls.
           @param needResolve  Whether the target of the call needs resolution?
        """
        log("call " + meth.show + ", this = " + value.show + ", args = " + args.map(_.value.show), printer, (_: Value).show):
            match value.filterClass(meth.owner):
            case UnknownValue:
                reportWarningForUnknownValue("Using unknown value. " + Trace.show, Trace.position)
            case Package(packageModuleClass):
                if meth.equals(defn.throwMethod): Bottom
                else if meth.owner.denot.isPackageObject:
                    # calls on packages are unexpected. However the typer might mistakenly
                    # set the receiver to be a package instead of package object.
                    # See packageObjectStringInterpolator.scala
                    # Method call on package object instead
                    packageObj = accessObject(meth.owner.moduleClass.asClass)
                    call(packageObj, meth, args, receiver, superType, needResolve)
                else:
                    report.warning(
                        "[Internal error] Unexpected call on package = " + value.show + ", meth = " + meth.show + Trace.show,
                        Trace.position
                    )
                    Bottom
            case SafeValue(_) as v:
                if v.typeSymbol == defn.NullClass:
                    # call on Null is sensible on AST level but not in practice
                    Bottom
                else:
                    # Assume such method is pure. Check return type, only try to analyze body if return type is not safe
                    target = resolve(v.typeSymbol.asClass, meth)
                    targetType = target.denot.info
                    returnType = targetType.finalResultType
                    typeSymbol = SafeValue.getSafeTypeSymbol(returnType)
                    if typeSymbol.isDefined:
                        # since method is pure and return type is safe, no need to analyze method body
                        SafeValue(typeSymbol.get)
                    else if not target.hasSource: UnknownValue
                    else:
                        ddef = target.defTree.asInstanceOf[DefDef]
                        cls = target.owner.enclosingClass.asClass
                        # convert SafeType to an InstanceRef before analyzing method body
                        ref = InstanceRef(cls, Bottom, Env.NoEnv, NoSymbol)
                        call(ref, meth, args, receiver, superType, needResolve)
            case Bottom: Bottom
            # Bottom arguments mean unreachable call
            case _ if args.map(_.value).contains(Bottom): Bottom
            case (arr: ArrayRef):
                target = resolve(defn.ArrayClass, meth)
                if target == defn.Array_apply or target == defn.Array_clone:
                    if arr.owner == State.currentObject: arr.readElement
                    else:
                        errorReadOtherStaticObject(State.currentObject, arr)
                        Bottom
                else if target == defn.Array_update:
                    assert(args.size == 2, "Incorrect number of arguments for Array update, found = " + args.size)
                    if arr.owner != State.currentObject: errorMutateOtherStaticObject(State.currentObject, arr)
                    else: arr.writeElement(args.tail.head.value)
                    Bottom
                else:
                    # Array.length is OK
                    SafeValue(defn.IntType)
            case (ref: Ref):
                target =
                    if not needResolve: meth
                    else if superType.exists: meth
                    else if meth.name.`is`(SuperAccessorName): ResolveSuper.rebindSuper(ref.klass, meth)
                    else: resolve(ref.klass, meth)

                if target.isOneOf(Flags.Method):
                    if target.owner == defn.ArrayModuleClass and target.name == nme.apply:
                        arr = ArrayRef(State.currentObject, summon[Regions.Data])
                        arr.writeElement(args.map(_.value).join)
                        arr
                    else if target.equals(defn.Predef_classOf):
                        # Predef.classOf is a stub method in tasty and is replaced in backend
                        UnknownValue
                    else if target.hasSource:
                        cls = target.owner.enclosingClass.asClass
                        ddef = target.defTree.asInstanceOf[DefDef]
                        meth = ddef.symbol
                        val (thisV: ThisValue, outerEnv) =
                            if meth.owner.enclosingMethod == cls.primaryConstructor:
                                # meth is top-level method
                                (ref, Env.NoEnv)
                            else:
                                enclosingMethod = meth.owner.enclosingMethod
                                outerEnvs = Env.resolveEnvByMethod(enclosingMethod, ref, summon[Scope])
                                (outerEnvs.joinThisV, outerEnvs)
                        env2 = Env.ofDefDef(ddef, args.map(_.value), thisV, outerEnv)
                        extendTrace(ddef):
                            State.recordCall()
                            witness val given_Scope: Scope = env2
                            cache.cachedEval(ref, ddef.rhs, cacheResult = True): expr =>
                                Returns.installHandler(meth)
                                res = cases(expr, thisV, cls)
                                returns = Returns.popHandler(meth)
                                res.join(returns)
                    else: UnknownValue
                else if target.exists: select(ref, target, receiver, needResolve = False)
                else if ref.klass.isSubClass(receiver.widenSingleton.classSymbol):
                    report.warning(
                        "[Internal error] Unexpected resolution failure: ref.klass = " + ref.klass.show + ", meth = " + meth.show + Trace.show,
                        Trace.position
                    )
                    Bottom
                else:
                    # This is possible due to incorrect type cast.
                    # See tests/init/pos/Type.scala
                    Bottom
            case Fun(code, thisVOfClosure, klass, scope):
                # meth == NoSymbol for poly functions
                if meth.name == nme.tupled: value  # a call like `fun.tupled`
                else:
                    match code:
                    case (ddef: DefDef):
                        if meth.name == nme.apply:
                            funEnv =
                                match scope:
                                case (ref: Ref): Env.ofDefDef(ddef, args.map(_.value), thisVOfClosure, Env.NoEnv)
                                case (env: Env.EnvRef): Env.ofDefDef(ddef, args.map(_.value), thisVOfClosure, Env.EnvSet(Set(env)))

                            witness val given_Scope: Scope = funEnv
                            extendTrace(code):
                                State.recordCall()
                                eval(ddef.rhs, thisVOfClosure, klass, cacheResult = True)
                        else if meth.owner == defn.AnyClass or meth.owner == defn.ObjectClass: value
                        else:
                            # The methods defined in `Any` and `AnyRef` are trivial and don't affect initialization.

                            # In future, we will have Tasty for stdlib classes and can abstractly interpret that Tasty.
                            # For now, return `UnknownValue` to ensure soundness and trigger a warning when BestEffort = false.
                            UnknownValue
                    case _:
                        # Should be unreachable, by-name closures are handled by readLocal
                        report.warning(
                            "[Internal error] Only DefDef should be possible here, but found " + code.show + ". " + Trace.show,
                            Trace.position
                        )
                        Bottom
            case ValueSet(vs): vs.map(v => call(v, meth, args, receiver, superType)).join

    open def callConstructor(value: Value, ctor: Symbol, args: List[ArgInfo]): Contextual[Value] =
        """ Handle constructor calls `<init>(args)`.

           @param value        The value for the receiver.
           @param ctor         The symbol of the target method.
           @param args         Arguments of the constructor call (all parameter blocks flatten to a list).
        """
        log("call " + ctor.show + ", args = " + args.map(_.value.show), printer, (_: Value).show):
            match value:
            case (ref: Ref):
                if ctor.hasSource:
                    cls = ctor.owner.enclosingClass.asClass
                    ddef = ctor.defTree.asInstanceOf[DefDef]
                    witness val given_Scope: Scope = ref
                    if ctor.isPrimaryConstructor:
                        tpl = cls.defTree.asInstanceOf[TypeDef].rhs.asInstanceOf[Template]
                        params = tpl.constr.termParamss.flatten.map(_.symbol)
                        paramMap = params.zip(args.map(_.value))
                        paramMap.foreach(ref.initVal(_, _))
                        extendTrace(cls.defTree)(eval(tpl, ref, cls, cacheResult = True))
                    else:
                        extendTrace(ddef):
                            # The return values for secondary constructors can be ignored
                            State.recordCall()
                            Returns.installHandler(ctor)
                            eval(ddef.rhs, ref, cls, cacheResult = True)
                            Returns.popHandler(ctor)
                            value
                else:
                    # no source code available
                    UnknownValue
            case ValueSet(values) if values.size == 1: callConstructor(values.head, ctor, args)
            case _:
                report.warning(
                    "[Internal error] unexpected constructor call, meth = " + ctor + ", this = " + value + Trace.show,
                    Trace.position
                )
                Bottom

    open def select(value: Value, field: Symbol, receiver: Type, needResolve: Boolean = True): Contextual[Value] =
        """ Handle selection `e.f`.

           @param value        The value for the receiver.
           @param field        The symbol of the target field (could be virtual or abstract).
           @param receiver     The type of the receiver.
           @param needResolve  Whether the target of the selection needs resolution?
        """
        log("select " + field.show + ", this = " + value.show, printer, (_: Value).show):
            match value.filterClass(field.owner):
            case UnknownValue:
                reportWarningForUnknownValue("Using unknown value. " + Trace.show, Trace.position)
            case (arr: ArrayRef):
                report.warning(
                    "[Internal error] unexpected tree in selecting an array, array = " + arr.show + Trace.show,
                    Trace.position
                )
                Bottom
            case SafeValue(_) as v:
                if v.typeSymbol != defn.NullClass:
                    # selection on Null is sensible on AST level; no warning for it
                    report.warning(
                        "[Internal error] Unexpected selection on safe value " + v.show + ", field = " + field.show + ". " + Trace.show,
                        Trace.position
                    )
                Bottom
            case Package(packageModuleClass):
                if field.isStaticObject: accessObject(field.moduleClass.asClass)
                else if field.`is`(Flags.Package): Package(field)
                else:
                    report.warning(
                        "[Internal error] Unexpected selection on package " + packageModuleClass.show + ", field = " + field.show + Trace.show,
                        Trace.position
                    )
                    Bottom
            case (ref: Ref):
                target = if needResolve: resolve(ref.klass, field) else: field
                if target.`is`(Flags.Lazy):
                    #[ select a lazy field ]# if ref.hasVal(target): ref.valValue(target)
                    else if target.hasSource:
                        rhs = target.defTree.asInstanceOf[ValDef].rhs
                        witness val given_Scope: Scope = Env.ofByName(target, rhs, ref, Env.NoEnv)
                        result = eval(rhs, ref, target.owner.asClass, cacheResult = True)
                        ref.initVal(target, result)
                        result
                    else: UnknownValue
                else if target.exists:
                    def isNextFieldOfColonColon: Boolean = ref.klass == defn.ConsClass and target.name == nme.next
                    if target.isMutableVarOrAccessor and not isNextFieldOfColonColon:
                        if ref.hasVar(target):
                            if ref.owner == State.currentObject: ref.varValue(target)
                            else:
                                errorReadOtherStaticObject(State.currentObject, ref)
                                Bottom
                        else if ref.isObjectRef and ref.klass.hasSource:
                            errorReadUninitializedField(ref.asObjectRef, field)
                            Bottom
                        else:
                            # initialization error, reported by the initialization checker
                            Bottom
                    else if ref.hasVal(target): ref.valValue(target)
                    else if ref.isObjectRef and ref.klass.hasSource:
                        errorReadUninitializedField(ref.asObjectRef, field)
                        Bottom
                    else:
                        # initialization error, reported by the initialization checker
                        Bottom
                else if ref.klass.isSubClass(receiver.widenSingleton.classSymbol):
                    report.warning(
                        "[Internal error] Unexpected resolution failure: ref.klass = " + ref.klass.show + ", field = " + field.show + Trace.show,
                        Trace.position
                    )
                    Bottom
                else:
                    # This is possible due to incorrect type cast or accessing standard library objects
                    # See tests/init/pos/Type.scala / tests/init/warn/unapplySeq-implicit-arg2.scala
                    UnknownValue
            case (fun: Fun):
                report.warning(
                    "[Internal error] unexpected tree in selecting a function, fun = " + fun.code.show + Trace.show,
                    fun.code
                )
                Bottom
            case Bottom: Bottom
            case ValueSet(values): values.map(ref => select(ref, field, receiver)).join

    open def assign(lhs: Value, field: Symbol, rhs: Value, rhsTyp: Type): Contextual[Value] =
        """ Handle assignment `lhs.f = rhs`.

           @param lhs         The value of the object to be mutated.
           @param field       The symbol of the target field.
           @param rhs         The value to be assigned.
           @param rhsTyp      The type of the right-hand side.
        """
        log("Assign" + field.show + " of " + lhs.show + ", rhs = " + rhs.show, printer, (_: Value).show):
            match lhs.filterClass(field.owner):
            case UnknownValue:
                val _ = reportWarningForUnknownValue("Assigning to unknown value. " + Trace.show, Trace.position)
            case (p: Package):
                report.warning(
                    "[Internal error] unexpected tree in assignment, package = " + p.show + Trace.show,
                    Trace.position
                )
            case (fun: Fun):
                report.warning(
                    "[Internal error] unexpected tree in assignment, fun = " + fun.code.show + Trace.show,
                    Trace.position
                )
            case (arr: ArrayRef):
                report.warning(
                    "[Internal error] unexpected tree in assignment, array = " + arr.show + " field = " + field + Trace.show,
                    Trace.position
                )
            case SafeValue(_):
                report.warning("Assigning to base value is forbidden. " + Trace.show, Trace.position)
            case ValueSet(values): values.foreach(ref => assign(ref, field, rhs, rhsTyp))
            case (ref: Ref):
                if ref.hasVar(field):
                    if ref.owner != State.currentObject: errorMutateOtherStaticObject(State.currentObject, ref)
                    else: Heap.writeJoinVal(ref, field, rhs)
                else:
                    report.warning(
                        "Mutating a field before its initialization: " + field.show + ". " + Trace.show,
                        Trace.position
                    )
            Bottom

    open def instantiate(outer: Value, klass: ClassSymbol, ctor: Symbol, args: List[ArgInfo]): Contextual[Value] =
        """Handle new expression `new p.C(args)`.
           The actual instance might be cached without running the constructor.
           See tests/init-global/pos/cache-constructor.scala

           @param outer       The value for `p`.
           @param klass       The symbol of the class `C`.
           @param ctor        The symbol of the target constructor.
           @param args        The arguments passsed to the constructor.
        """
        log("instantiating " + klass.show + ", outer = " + outer + ", args = " + args.map(_.value.show), printer, (_: Value).show):
            match outer.filterClass(klass.owner):
            case (_: Fun) | (_: ArrayRef) | SafeValue(_):
                report.warning(
                    "[Internal error] unexpected outer in instantiating a class, outer = " + outer.show + ", class = " + klass.show + ", " + Trace.show,
                    Trace.position
                )
                Bottom
            case UnknownValue:
                reportWarningForUnknownValue("Instantiating when outer is unknown. " + Trace.show, Trace.position)
            case (outer: (Ref | Package)):
                if klass == defn.ArrayClass:
                    match args.head.tree.tpe:
                    case ConstantType(Constants.Constant(0)):
                        # new Array(0)
                        Bottom
                    case _:
                        arr = ArrayRef(State.currentObject, summon[Regions.Data])
                        arr
                else:
                    val (outerThis, outerEnv) =
                        match outer:
                        case Package(_): #[ For top-level classes ]# (Bottom, Env.NoEnv)
                        case (outer: ThisValue):
                            if klass.owner.`is`(Flags.Package):
                                report.warning(
                                    "[Internal error] top-level class should have `Package` as outer, class = " + klass.show + ", outer = " + outer.show + ", " + Trace.show,
                                    Trace.position
                                )
                                (Bottom, Env.NoEnv)
                            else:
                                # enclosingClass is specially handled for java static terms, so use `lexicallyEnclosingClass` here
                                outerCls = klass.owner.lexicallyEnclosingClass.asClass
                                # When `klass` is directly nested in `outerCls`, `outerCls`.enclosingMethod returns its primary constructor
                                if klass.owner.enclosingMethod == outerCls.primaryConstructor: (outer, Env.NoEnv)
                                else:
                                    outerEnvs = Env.resolveEnvByMethod(klass.owner.enclosingMethod, outer, summon[Scope])
                                    (outer, outerEnvs)
                    instance = InstanceRef(klass, outerThis, outerEnv, ctor)
                    callConstructor(instance, ctor, args)
            case ValueSet(values): values.map(ref => instantiate(ref, klass, ctor, args)).join

    open def initLocal(sym: Symbol, value: Value): Contextual[Unit] =
        """ Handle local variable definition, `val x = e` or `var x = e`.

           @param sym          The symbol of the variable.
           @param value        The value of the initializer.
        """
        log("initialize local " + sym.show + " with " + value.show, printer):
            if sym.`is`(Flags.Mutable): Env.setLocalVar(sym, value) else: Env.setLocalVal(sym, value)

    open def readLocal(thisV: ThisValue, sym: Symbol): Contextual[Value] =
        """ Read local variable `x`.

           @param thisV        The value for `this` where the variable is used.
           @param sym          The symbol of the variable.
        """
        log("reading local " + sym.show, printer, (_: Value).show):
            def isByNameParam(sym: Symbol) = sym.`is`(Flags.Param) and sym.info.isInstanceOf[ExprType]

            def evalByNameParam(value: Value): Contextual[Value] =
                match value:
                case Fun(code, thisV, klass, scope):
                    byNameEnv =
                        match scope:
                        case (ref: Ref): Env.ofByName(sym, code, thisV, Env.NoEnv)  # for by-name arguments of constructors
                        case (env: Env.EnvRef): Env.ofByName(sym, code, thisV, Env.EnvSet(Set(env)))  # for by-name arguments of methods/functions

                    witness val given_Scope: Scope = byNameEnv
                    eval(code, thisV, klass, cacheResult = True)
                case UnknownValue:
                    reportWarningForUnknownValue("Calling on unknown value. " + Trace.show, Trace.position)
                case Bottom: Bottom
                case ValueSet(values): values.map(evalByNameParam(_)).join
                case (_: Ref) | (_: ArrayRef) | (_: Package) | SafeValue(_):
                    report.warning(
                        "[Internal error] Unexpected by-name value " + value.show + ". " + Trace.show,
                        Trace.position
                    )
                    Bottom
            end evalByNameParam

            # Can't use enclosingMethod here because values defined in a by-name closure will have the wrong enclosingMethod,
            # since our phase is before elimByName.
            match Env.resolveEnvByValue(sym, thisV, summon[Scope]):
            case Some(envSet):
                if sym.`is`(Flags.Mutable):
                    # Assume forward reference check is doing a good job
                    envsOwnedByOthers = envSet.envs.filter(_.owner != State.currentObject)
                    if envsOwnedByOthers.isEmpty: envSet.lookupSymbol(sym)
                    else:
                        errorReadOtherStaticObject(State.currentObject, envsOwnedByOthers.head)
                        Bottom
                else if sym.`is`(Flags.Lazy):
                    outerThis = envSet.joinThisV
                    witness val given_Scope: Scope = Env.ofByName(sym, sym.defTree, outerThis, envSet)
                    rhs = sym.defTree.asInstanceOf[ValDef].rhs
                    eval(rhs, outerThis, sym.enclosingClass.asClass, cacheResult = True)
                else:
                    # Assume forward reference check is doing a good job
                    value = envSet.lookupSymbol(sym)
                    if isByNameParam(sym): evalByNameParam(value) else: value
            case `None`:
                if isByNameParam(sym):
                    report.warning("Calling cold by-name alias. " + Trace.show, Trace.position)
                    Bottom
                else: UnknownValue

    open def writeLocal(thisV: ThisValue, sym: Symbol, value: Value): Contextual[Value] =
        """ Handle local variable assignmenbt, `x = e`.

           @param thisV        The value for `this` where the assignment locates.
           @param sym          The symbol of the variable.
           @param value        The value of the rhs of the assignment.
        """
        log("write local " + sym.show + " with " + value.show, printer, (_: Value).show):
            assert(sym.`is`(Flags.Mutable), "Writing to immutable variable " + sym.show)
            # Can't use enclosingMethod here because values defined in a by-name closure will have the wrong enclosingMethod,
            # since our phase is before elimByName.
            match Env.resolveEnvByValue(sym, thisV, summon[Scope]):
            case Some(envSet):
                envsOwnedByOthers = envSet.envs.filter(_.owner != State.currentObject)
                if not envsOwnedByOthers.isEmpty:
                    errorMutateOtherStaticObject(State.currentObject, envsOwnedByOthers.head)
                else: envSet.envs.foreach(EnvMap.writeJoinVal(_, sym, value))
            case _: report.warning("Assigning to variables in outer scope. " + Trace.show, Trace.position)
            Bottom

    # -------------------------------- algorithm --------------------------------

    private def accessObject(classSym: ClassSymbol)(using Context, State.Data, Trace, Heap.MutableData, EnvMap.EnvMapMutableData): ObjectRef =
        """ Check an individual object"""
        log("accessing " + classSym.show, printer, (_: Value).show):
            if classSym.hasSource:
                obj = State.checkObjectAccess(classSym)
                if not obj.isAfterSuperCall:
                    report.warning(
                        "Accessing " + obj.klass + " before the super constructor of the object finishes! " + Trace.show,
                        Trace.position
                    )
                obj
            else:
                obj = ObjectRef(classSym)
                obj.setAfterSuperCall()
                obj

    open def checkClasses(classes: List[ClassSymbol])(using Context): Unit =
        witness val given_Data: State.Data = new State.Data
        witness val given_Trace: Trace = Trace.empty
        witness val given_MutableData: Heap.MutableData = Heap.empty  # TODO: do garbage collection on the heap
        witness val given_EnvMapMutableData: EnvMap.EnvMapMutableData = EnvMap.empty
        for classSym in classes:
            if classSym.isStaticObject: accessObject(classSym)

    open def eval(expr: Tree, thisV: ThisValue, klass: ClassSymbol, cacheResult: Boolean = False): Contextual[Value] =
        """ Evaluate an expression with the given value for `this` in a given class `klass`

            Note that `klass` might be a super class of the object referred by `thisV`.
            The parameter `klass` is needed for `this` resolution. Consider the following code:

            class A {
              A.this
              class B extends A { A.this }
            }

            As can be seen above, the meaning of the expression `A.this` depends on where
            it is located.

            This method only handles cache logic and delegates the work to `cases`.

           @param expr        The expression to be evaluated.
           @param thisV       The value for `C.this` where `C` is represented by the parameter `klass`.
           @param klass       The enclosing class where the expression is located.
           @param cacheResult It is used to reduce the size of the cache.
        """
        log("evaluating " + expr.show + ", this = " + thisV.show + ", regions = " + Regions.show + " in " + klass.show, printer, (_: Value).show):
            cache.cachedEval(thisV, expr, cacheResult)(expr => cases(expr, thisV, klass))

    open def evalExprs(exprs: List[Tree], thisV: ThisValue, klass: ClassSymbol): Contextual[List[Value]] =
        """ Evaluate a list of expressions"""
        exprs.map(expr => eval(expr, thisV, klass))

    open def cases(expr: Tree, thisV: ThisValue, klass: ClassSymbol): Contextual[Value] =
        """ Handles the evaluation of different expressions

            Note: Recursive call should go to `eval` instead of `cases`.

           @param expr   The expression to be evaluated.
           @param thisV  The value for `C.this` where `C` is represented by the parameter `klass`.
           @param klass  The enclosing class where the expression `expr` is located.
        """
        log("evaluating " + expr.show + ", this = " + thisV.show + " in " + klass.show, printer, (_: Value).show):
            trace2 = trace.add(expr)
            match expr:
            case Ident(nme.WILDCARD):
                # TODO:  disallow `var x: T = _`
                Bottom
            case Ident(name) as id if not id.symbol.`is`(Flags.Method):
                assert(name.isTermName, "type trees should not reach here")
                withTrace(trace2)(evalType(expr.tpe, thisV, klass))
            case NewExpr(tref, New(tpt), ctor, argss):
                # check args
                args = evalArgs(argss.flatten, thisV, klass)
                cls = tref.classSymbol.asClass
                withTrace(trace2):
                    outer = outerValue(tref, thisV, klass)
                    instantiate(outer, cls, ctor, args)
            case TypeCast(elem, tpe): eval(elem, thisV, klass).filterType(tpe)
            case Apply(ref, arg :: Nil) if ref.symbol == defn.InitRegionMethod:
                regions2 = Regions.extend(expr.sourcePos)
                if Regions.exists(expr.sourcePos):
                    report.warning("Cyclic region detected. Trace:\n" + Trace.show, expr)
                    Bottom
                else:
                    witness val given_Data: Regions.Data = regions2
                    eval(arg, thisV, klass)
            case Call(ref, argss):
                # check args
                args = evalArgs(argss.flatten, thisV, klass)
                match ref:
                case Select(supert: Super, _):
                    val SuperType(thisTp, superTp) = (supert.tpe: @unchecked)

                    thisValue2 =
                        extendTrace(ref):
                            match thisTp:
                            case (thisTp: ThisType): evalType(thisTp, thisV, klass)
                            case AndType(thisTp: ThisType, _): evalType(thisTp, thisV, klass)
                            case _:
                                report.warning("[Internal error] Unexpected type " + thisTp.show + ", trace:\n" + Trace.show, ref)
                                Bottom

                    withTrace(trace2)(call(thisValue2, ref.symbol, args, thisTp, superTp))
                case Select(qual, _):
                    receiver = eval(qual, thisV, klass)
                    if ref.symbol.isConstructor: withTrace(trace2)(callConstructor(receiver, ref.symbol, args))
                    else: withTrace(trace2)(call(receiver, ref.symbol, args, receiver = qual.tpe, superType = NoType))
                case (id: Ident):
                    match id.tpe:
                    case TermRef(NoPrefix, _):
                        # resolve this for the local method
                        enclosingClass = id.symbol.owner.enclosingClass.asClass
                        thisValue2 = extendTrace(ref)(resolveThis(enclosingClass, thisV, klass))
                        # local methods are not a member, but we can reuse the method `call`
                        withTrace(trace2):
                            call(thisValue2, id.symbol, args, receiver = NoType, superType = NoType, needResolve = False)
                    case TermRef(prefix, _):
                        receiver = withTrace(trace2)(evalType(prefix, thisV, klass))
                        if id.symbol.isConstructor: withTrace(trace2)(callConstructor(receiver, id.symbol, args))
                        else: withTrace(trace2)(call(receiver, id.symbol, args, receiver = prefix, superType = NoType))
            case Select(qualifier, name):
                qual = eval(qualifier, thisV, klass)
                match name:
                case OuterSelectName(_, _):
                    current = qualifier.tpe.classSymbol
                    target = expr.tpe.widenSingleton.classSymbol.asClass
                    withTrace(trace2)(resolveThis(target, qual.asInstanceOf[ThisValue], klass))
                case _: withTrace(trace2)(select(qual, expr.symbol, receiver = qualifier.tpe))
            case (_: This): evalType(expr.tpe, thisV, klass)
            case Literal(const): SafeValue(const.tpe)
            case Typed(expr, tpt):
                if tpt.tpe.hasAnnotation(defn.UncheckedAnnot): Bottom else: eval(expr, thisV, klass)
            case NamedArg(name, arg): eval(arg, thisV, klass)
            case Assign(lhs, rhs):
                var isLocal := False

                receiver =
                    match lhs:
                    case Select(qual, _): eval(qual, thisV, klass)
                    case (id: Ident):
                        match id.tpe:
                        case TermRef(NoPrefix, _):
                            isLocal := True
                            thisV
                        case TermRef(prefix, _): extendTrace(id)(evalType(prefix, thisV, klass))

                value = eval(rhs, thisV, klass)
                if isLocal: writeLocal(thisV, lhs.symbol, value)
                else: withTrace(trace2)(assign(receiver, lhs.symbol, value, rhs.tpe))
            case closureDef(ddef): Fun(ddef, thisV, klass, summon[Scope])
            case PolyFun(ddef): Fun(ddef, thisV, klass, summon[Scope])
            case Block(stats, expr):
                evalExprs(stats, thisV, klass)
                eval(expr, thisV, klass)
            case If(cond, thenp, elsep):
                eval(cond, thisV, klass)
                evalExprs(thenp :: elsep :: Nil, thisV, klass).join
            case Annotated(arg, annot):
                if expr.tpe.hasAnnotation(defn.UncheckedAnnot): Bottom else: eval(arg, thisV, klass)
            case Match(scrutinee, cases):
                scrutineeValue = eval(scrutinee, thisV, klass)
                patternMatch(scrutineeValue, cases, thisV, klass)
            case Return(expr, _ as `from`):
                Returns.handle(`from`.symbol, eval(expr, thisV, klass))
                Bottom
            case WhileDo(cond, body):
                evalExprs(cond :: body :: Nil, thisV, klass)
                Bottom
            case Labeled(_, expr): eval(expr, thisV, klass)
            case Try(block, cases, finalizer):
                res = evalExprs(block :: cases.map(_.body), thisV, klass).join
                if not finalizer.isEmpty: eval(finalizer, thisV, klass)
                res
            case SeqLiteral(elems, elemtpt):
                # Obtain the output Seq from SeqLiteral tree by calling respective wrapArrayMethod
                wrapArrayMethodName = ast.tpd.wrapArrayMethodName(elemtpt.tpe)
                meth = defn.getWrapVarargsArrayModule.requiredMethod(wrapArrayMethodName)
                module = defn.getWrapVarargsArrayModule.moduleClass.asClass
                args = evalArgs(elems.map(Arg.apply), thisV, klass)
                arr = ArrayRef(State.currentObject, summon[Regions.Data])
                arr.writeElement(args.map(_.value).join)
                call(
                    accessObject(module),
                    meth,
                    List(ArgInfo(arr, summon[Trace], EmptyTree)),
                    module.typeRef,
                    NoType
                )
            case Inlined(call, bindings, expansion):
                evalExprs(bindings, thisV, klass)
                eval(expansion, thisV, klass)
            case Thicket(List()):
                # possible in try/catch/finally, see tests/crash/i6914.scala
                Bottom
            case (vdef: ValDef):
                # local val definition
                sym = vdef.symbol
                if not sym.`is`(Flags.Lazy):
                    rhs = eval(vdef.rhs, thisV, klass)
                    initLocal(sym, rhs)
                Bottom
            case (ddef: DefDef):
                # local method
                Bottom
            case (tdef: TypeDef):
                # local type definition
                Bottom
            case (_: Import) | (_: Export): Bottom
            case (tpl: Template): init(tpl, thisV.asInstanceOf[Ref], klass)
            case _:
                report.warning("[Internal error] unexpected tree: " + expr + "\n" + Trace.show, expr)
                Bottom

    open def patternMatch(scrutinee: Value, cases: List[CaseDef], thisV: ThisValue, klass: ClassSymbol): Contextual[Value] =
        """ Evaluate the cases against the scrutinee value.

            It returns the scrutinee in most cases. The main effect of the function is for its side effects of adding bindings
            to the environment.

            See https://docs.scala-lang.org/scala3/reference/changed-features/pattern-matching.html

            @param scrutinee   The abstract value of the scrutinee.
            @param cases       The cases to match.
            @param thisV       The value for `C.this` where `C` is represented by `klass`.
            @param klass       The enclosing class where the type `tp` is located.
        """
        # expected member types for `unapplySeq`
        def lengthType = ExprType(defn.IntType)
        def lengthCompareType = MethodType(List(defn.IntType), defn.IntType)
        def applyType(elemTp: Type) = MethodType(List(defn.IntType), elemTp)

        def dropType(elemTp: Type) =
            MethodType(List(defn.IntType), defn.CollectionSeqType.appliedTo(elemTp))

        def toSeqType(elemTp: Type) = ExprType(defn.CollectionSeqType.appliedTo(elemTp))

        def getMemberMethod(receiver: Type, name: TermName, tp: Type): Denotation =
            receiver.member(name).suchThat(receiver.memberInfo(_) <:< tp)

        def evalPattern(scrutinee: Value, pat: Tree): (Type, Value) =
            """ Abstract evaluation of patterns.

                It augments the local environment for bound pattern variables. As symbols are globally
                unique, we can put them in a single environment.

                Currently, we assume all cases are reachable, thus all patterns are assumed to match.
            """
            log("match " + scrutinee.show + " against " + pat.show, printer, (_: (Type, Value))._2.show):
                trace2 = Trace.trace.add(pat)
                match pat:
                case Alternative(pats):
                    val (types, values) = pats.map(evalPattern(scrutinee, _)).unzip
                    orType = types.fold(defn.NothingType)(OrType(_, _, False))
                    (orType, values.join)
                case Bind(_, pat) as bind:
                    val (tpe, value) = evalPattern(scrutinee, pat)
                    initLocal(bind.symbol, value)
                    (tpe, value)
                case UnApply(fun, implicits, pats):
                    witness val given_Trace: Trace = trace2
                    fun1 = funPart(fun)
                    funRef = fun1.tpe.asInstanceOf[TermRef]
                    unapplyResTp = funRef.widen.finalResultType

                    receiverType =
                        match fun1:
                        case (ident: Ident): funRef.prefix
                        case (select: Select): select.qualifier.tpe

                    receiver =
                        match fun1:
                        case (ident: Ident): evalType(funRef.prefix, thisV, klass)
                        case (select: Select): eval(select.qualifier, thisV, klass)

                    def implicitArgsBeforeScrutinee(fun: Tree): Contextual[List[ArgInfo]] =
                        match fun:
                        case Apply(f, implicitArgs):
                            implicitArgsBeforeScrutinee(f) ++ evalArgs(implicitArgs.map(Arg.apply), thisV, klass)
                        case _: List()

                    implicitArgsAfterScrutinee = evalArgs(implicits.map(Arg.apply), thisV, klass)

                    args =
                        implicitArgsBeforeScrutinee(fun) ++ (ArgInfo(scrutinee, summon[Trace], EmptyTree) :: implicitArgsAfterScrutinee)

                    unapplyRes =
                        call(receiver, funRef.symbol, args, funRef.prefix, superType = NoType, needResolve = True)

                    if fun.symbol.name == nme.unapplySeq:
                        var resultTp := unapplyResTp
                        var elemTp := unapplySeqTypeElemTp(resultTp)
                        var arity := productArity(resultTp, NoSourcePosition)
                        var needsGet := False
                        if (not elemTp.exists and arity <= 0):
                            needsGet := True
                            resultTp := resultTp.select(nme.get).finalResultType
                            elemTp := unapplySeqTypeElemTp(resultTp.widen)
                            arity := productSelectorTypes(resultTp, NoSourcePosition).size
                        var resToMatch := unapplyRes
                        if needsGet:
                            # Get match
                            isEmptyDenot = unapplyResTp.member(nme.isEmpty).suchThat(_.info.isParameterless)
                            call(unapplyRes, isEmptyDenot.symbol, Nil, unapplyResTp, superType = NoType, needResolve = True)
                            getDenot = unapplyResTp.member(nme.get).suchThat(_.info.isParameterless)
                            resToMatch :=
                                call(unapplyRes, getDenot.symbol, Nil, unapplyResTp, superType = NoType, needResolve = True)
                        if elemTp.exists:
                            # sequence match
                            evalSeqPatterns(resToMatch, resultTp, elemTp, pats)
                        else:
                            # product sequence match
                            selectors = productSelectors(resultTp)
                            assert(selectors.length <= pats.length)
                            selectors.init.zip(pats).map: (sel, pat) =>
                                selectRes = call(resToMatch, sel, Nil, resultTp, superType = NoType, needResolve = True)
                                evalPattern(selectRes, pat)
                            seqPats = pats.drop(selectors.length - 1)
                            toSeqRes = call(resToMatch, selectors.last, Nil, resultTp, superType = NoType, needResolve = True)
                            toSeqResTp = resultTp.memberInfo(selectors.last).finalResultType
                            elemTp := unapplySeqTypeElemTp(toSeqResTp)
                            # elemTp must conform to the signature in sequence match
                            assert(
                                elemTp.exists,
                                "Product sequence match fails on " + pat + " since last element type of product is " + toSeqResTp
                            )
                            evalSeqPatterns(toSeqRes, toSeqResTp, elemTp, seqPats)
                    else if isProductMatch(unapplyResTp, pats.length):
                        # TODO: refactor the code of product sequence match, avoid passing NoType to parameter elemTp in evalSeqPatterns

                        # distribute unapply to patterns

                        # product match
                        selectors = productSelectors(unapplyResTp)
                        assert(selectors.length == pats.length)
                        selectors.zip(pats).map: (sel, pat) =>
                            selectRes = call(unapplyRes, sel, Nil, unapplyResTp, superType = NoType, needResolve = True)
                            evalPattern(selectRes, pat)
                    else if unapplyResTp <:< defn.BooleanType:
                        # Boolean extractor, do nothing
                        ()
                    else:
                        # Get match
                        isEmptyDenot = unapplyResTp.member(nme.isEmpty).suchThat(_.info.isParameterless)
                        call(unapplyRes, isEmptyDenot.symbol, Nil, unapplyResTp, superType = NoType, needResolve = True)
                        getDenot = unapplyResTp.member(nme.get).suchThat(_.info.isParameterless)

                        getRes =
                            call(unapplyRes, getDenot.symbol, Nil, unapplyResTp, superType = NoType, needResolve = True)

                        if pats.length == 1:
                            # single match
                            evalPattern(getRes, pats.head)
                        else:
                            getResTp = getDenot.info.finalResultType
                            selectors = productSelectors(getResTp).take(pats.length)
                            selectors.zip(pats).map: (sel, pat) =>
                                selectRes = call(unapplyRes, sel, Nil, getResTp, superType = NoType, needResolve = True)
                                evalPattern(selectRes, pat)
                    # TODO: receiverType is the companion object type, not the class itself;
                    #       cannot filter scrutinee by this type
                    (receiverType, scrutinee)
                case Ident(nme.WILDCARD) | Ident(nme.WILDCARD_STAR): (defn.ThrowableType, scrutinee)
                case Typed(pat, typeTree):
                    val (_, value) = evalPattern(scrutinee.filterType(typeTree.tpe), pat)
                    (typeTree.tpe, value)
                case tree:
                    # For all other trees, the semantics is normal.
                    (defn.ThrowableType, eval(tree, thisV, klass))
        end evalPattern

        def evalSeqPatterns(scrutinee: Value, scrutineeType: Type, elemType: Type, pats: List[Tree])(using Trace): Unit =
            """Evaluate a sequence value against sequence patterns."""
            # call .lengthCompare or .length
            lengthCompareDenot = getMemberMethod(scrutineeType, nme.lengthCompare, lengthCompareType)
            if lengthCompareDenot.exists:
                call(
                    scrutinee,
                    lengthCompareDenot.symbol,
                    ArgInfo(UnknownValue, summon[Trace], EmptyTree) :: Nil,
                    scrutineeType,
                    superType = NoType,
                    needResolve = True
                )
            else:
                lengthDenot = getMemberMethod(scrutineeType, nme.length, lengthType)
                call(scrutinee, lengthDenot.symbol, Nil, scrutineeType, superType = NoType, needResolve = True)
            # call .apply
            applyDenot = getMemberMethod(scrutineeType, nme.apply, applyType(elemType))

            applyRes =
                call(
                    scrutinee,
                    applyDenot.symbol,
                    ArgInfo(SafeValue(defn.IntType), summon[Trace], EmptyTree) :: Nil,
                    scrutineeType,
                    superType = NoType,
                    needResolve = True
                )

            if endsInSpread(pats):
                if pats.size == 1:
                    # call .toSeq
                    toSeqDenot = getMemberMethod(scrutineeType, nme.toSeq, toSeqType(elemType))

                    toSeqRes =
                        call(scrutinee, toSeqDenot.symbol, Nil, scrutineeType, superType = NoType, needResolve = True)

                    evalPattern(toSeqRes, pats.head)
                else:
                    # call .drop
                    dropDenot = getMemberMethod(scrutineeType, nme.drop, dropType(elemType))

                    dropRes =
                        call(
                            scrutinee,
                            dropDenot.symbol,
                            ArgInfo(SafeValue(defn.IntType), summon[Trace], EmptyTree) :: Nil,
                            scrutineeType,
                            superType = NoType,
                            needResolve = True
                        )

                    for pat in pats.init: evalPattern(applyRes, pat)
                    evalPattern(dropRes, pats.last)
            else:
                # no patterns like `xs*`
                for pat in pats: evalPattern(applyRes, pat)
        end evalSeqPatterns

        def canSkipCase(remainingScrutinee: Value, catchValue: Value) =
            remainingScrutinee == Bottom or catchValue == Bottom

        var remainingScrutinee := scrutinee
        val caseResults: mutable.ArrayBuffer[Value] = mutable.ArrayBuffer()
        for caseDef in cases:
            val (tpe, value) = evalPattern(remainingScrutinee, caseDef.pat)
            eval(caseDef.guard, thisV, klass)
            if not canSkipCase(remainingScrutinee, value): caseResults.addOne(eval(caseDef.body, thisV, klass))
            if catchesAllOf(caseDef, tpe): remainingScrutinee := remainingScrutinee.remove(value)
        caseResults.join
    end patternMatch

    open def evalType(tp: Type, thisV: ThisValue, klass: ClassSymbol, elideObjectAccess: Boolean = False): Contextual[Value] =
        """ Handle semantics of leaf nodes

           For leaf nodes, their semantics is determined by their types.

           @param tp      The type to be evaluated.
           @param thisV   The value for `C.this` where `C` is represented by `klass`.
           @param klass   The enclosing class where the type `tp` is located.
           @param elideObjectAccess Whether object access should be omitted.

           Object access elission happens when the object access is used as a prefix
           in `new o.C` and `C` does not need an outer.
        """
        log("evaluating " + tp.show, printer, (_: Value).show):
            match tp:
            case (consttpe: ConstantType): SafeValue(consttpe.underlying)
            case (tmref: TermRef) if tmref.prefix == NoPrefix:
                sym = tmref.symbol
                if sym.`is`(Flags.Package): Package(sym)
                else if sym.owner.isClass:
                    # The typer incorrectly assigns a TermRef with NoPrefix for `config`,
                    # while the actual denotation points to the symbol of the class member
                    # instead of the parameter symbol for the primary constructor.
                    #
                    # abstract class Base(implicit config: Int)
                    # case class A(x: Int)(implicit config: Int) extends Base
                    evalType(sym.termRef, thisV, klass, elideObjectAccess)
                else: readLocal(thisV, sym)
            case (tmref: TermRef):
                sym = tmref.symbol
                if sym.isStaticObject:
                    if elideObjectAccess: ObjectRef(sym.moduleClass.asClass) else: accessObject(sym.moduleClass.asClass)
                else:
                    value = evalType(tmref.prefix, thisV, klass)
                    select(value, tmref.symbol, tmref.prefix)
            case ThisType(tref) as tp:
                sym = tref.symbol
                if sym.`is`(Flags.Package): Package(sym)
                else if sym.isStaticObject and sym != klass:
                    # The typer may use ThisType to refer to an object outside its definition.
                    if elideObjectAccess: ObjectRef(sym.moduleClass.asClass) else: accessObject(sym.moduleClass.asClass)
                else: resolveThis(tref.classSymbol.asClass, thisV, klass)
            case _: raise new Exception("unexpected type: " + tp + ", Trace:\n" + Trace.show)

    open def evalArgs(args: List[Arg], thisV: ThisValue, klass: ClassSymbol): Contextual[List[ArgInfo]] =
        """ Evaluate arguments of methods and constructors"""
        argInfos = new mutable.ArrayBuffer[ArgInfo]
        args.foreach: arg =>
            res = if arg.isByName: Fun(arg.tree, thisV, klass, summon[Scope]) else: eval(arg.tree, thisV, klass)
            argInfos += ArgInfo(res, trace.add(arg.tree), arg.tree)
        argInfos.toList

    open def init(tpl: Template, thisV: Ref, klass: ClassSymbol): Contextual[Ref] =
        """ Initialize part of an abstract object in `klass` of the inheritance chain

           @param tpl       The class body to be evaluated.
           @param thisV     The value of the current object to be initialized.
           @param klass     The class to which the template belongs.
        """
        log("init " + klass.show, printer, (_: Value).show):
            paramsMap =
                tpl.constr.termParamss.flatten.map(vdef => (vdef.name, thisV.valValue(vdef.symbol))).toMap

            # init param fields
            klass.paramGetters.foreach: acc =>
                value = paramsMap(acc.name.toTermName)
                if acc.`is`(Flags.Mutable): thisV.initVar(acc, value) else: thisV.initVal(acc, value)
                printer.println(acc.show + " initialized with " + value)
            # Tasks is used to schedule super constructor calls.
            # Super constructor calls are delayed until all outers are set.
            type Tasks = mutable.ArrayBuffer[() => Unit]

            def superCall(tref: TypeRef, ctor: Symbol, args: List[ArgInfo], tasks: Tasks): Unit =
                cls = tref.classSymbol.asClass
                # update outer for super class
                res = outerValue(tref, thisV, klass)
                match res:
                case (ref: Ref): thisV.initOuter(cls, ref)
                case (vs: ValueSet) if vs.isRefSet: thisV.initOuter(cls, vs)
                case (_: Package): thisV.initOuter(cls, Bottom)
                case _:
                    error = "[Internal error] Invalid outer value, cls = " + cls + ", value = " + res + Trace.show
                    report.warning(error, Trace.position)
                    return
                # follow constructor
                if cls.hasSource:
                    tasks.append: () =>
                        printer.println("init super class " + cls.show)
                        callConstructor(thisV, ctor, args)
                        ()

            # parents
            def initParent(parent: Tree, tasks: Tasks) =
                #[ TODO: store the parent objects and resolve `p.this` for parent classes `p` ]# match parent:
                case Block(stats, NewExpr(tref, New(tpt), ctor, argss)) as tree:  # can happen
                    evalExprs(stats, thisV, klass)
                    args = evalArgs(argss.flatten, thisV, klass)
                    superCall(tref, ctor, args, tasks)
                case NewExpr(tref, New(tpt), ctor, argss) as tree:  # extends A(args)
                    args = evalArgs(argss.flatten, thisV, klass)
                    superCall(tref, ctor, args, tasks)
                case _:  # extends A or extends A[T]
                    tref = typeRefOf(parent.tpe)
                    superCall(tref, tref.classSymbol.primaryConstructor, Nil, tasks)

            # see spec 5.1 about "Template Evaluation".
            # https://www.scala-lang.org/files/archive/spec/2.13/05-classes-and-objects.html
            if not klass.`is`(Flags.Trait):
                # outers are set first
                tasks = new mutable.ArrayBuffer[() => Unit]
                # 1. first init parent class recursively
                # 2. initialize traits according to linearization order
                superParent = tpl.parents.head
                superCls = superParent.tpe.classSymbol.asClass
                extendTrace(superParent)(initParent(superParent, tasks))
                parents = tpl.parents.tail
                mixins = klass.baseClasses.tail.takeWhile(_ != superCls)
                # The interesting case is the outers for traits.  The compiler
                # synthesizes proxy accessors for the outers in the class that extends
                # the trait. As those outers must be stable values, they are initialized
                # immediately following class parameters and before super constructor
                # calls and user code in the class body.
                mixins.reverse.foreach: mixin =>
                    match parents.find(_.tpe.classSymbol == mixin):
                    case Some(parent): extendTrace(parent)(initParent(parent, tasks))
                    case `None`:
                        # According to the language spec, if the mixin trait requires
                        # arguments, then the class must provide arguments to it explicitly
                        # in the parent list. That means we will encounter it in the Some
                        # branch.
                        #
                        # When a trait A extends a parameterized trait B, it cannot provide
                        # term arguments to B. That can only be done in a concrete class.
                        tref = typeRefOf(klass.typeRef.baseType(mixin).typeConstructor)
                        ctor = tref.classSymbol.primaryConstructor
                        if ctor.exists:
                            # The parameter check of traits comes late in the mixin phase.
                            # To avoid crash we supply hot values for erroneous parent calls.
                            # See tests/neg/i16438.scala.
                            val args: List[ArgInfo] =
                                ctor.info.paramInfoss.flatten.map(_ => new ArgInfo(Bottom, Trace.empty, EmptyTree))

                            extendTrace(superParent)(superCall(tref, ctor, args, tasks))
                # initialize super classes after outers are set
                tasks.foreach(task => task())
            if thisV.isInstanceOf[ObjectRef] and klass == thisV.klass: thisV.asObjectRef.setAfterSuperCall()
            # class body
            tpl.body.foreach:
                case (vdef: ValDef) if not vdef.symbol.`is`(Flags.Lazy) and not vdef.rhs.isEmpty:
                    sym = vdef.symbol
                    res = if (allowList.contains(sym)): Bottom else: eval(vdef.rhs, thisV, klass)
                    if sym.`is`(Flags.Mutable): thisV.initVar(sym, res) else: thisV.initVal(sym, res)
                case (_: MemberDef): ()
                case tree: eval(tree, thisV, klass)
            thisV

    open def resolveThis(target: ClassSymbol, thisV: ThisValue, klass: ClassSymbol, elideObjectAccess: Boolean = False): Contextual[ThisValue] =
        """ Resolve C.this that appear in `D.this`

           @param target  The class symbol for `C` for which `C.this` is to be resolved.
           @param thisV   The value for `D.this`.
           @param klass   The enclosing class `D` where `C.this` appears
           @param elideObjectAccess Whether object access should be omitted.

           Object access elision happens when the object access is used as a prefix
           in `new o.C` and `C` does not need an outer.
        """
        log("resolveThis target = " + target.show + ", this = " + thisV.show + ", klass = " + klass.show, printer, (_: Value).show):
            if target.`is`(Flags.Package):
                error = "[Internal error] target cannot be packages, target = " + target + Trace.show
                report.warning(error, Trace.position)
                Bottom
            else if target.isStaticObject:
                res = ObjectRef(target.moduleClass.asClass)
                if elideObjectAccess: res else: accessObject(target)
            else if target == klass: thisV
            else:
                # `target` must enclose `klass`
                assert(klass.ownersIterator.contains(target), target.show + " does not enclose " + klass.show)

                outerThis =
                    match thisV:
                    case (ref: Ref): ref.outerValue(klass)
                    case (refSet: RefSet): refSet.joinOuters(klass)

                outerCls = klass.owner.enclosingClass.asClass
                resolveThis(target, outerThis.asInstanceOf[ThisValue], outerCls, elideObjectAccess)

    open def outerValue(tref: TypeRef, thisV: ThisValue, klass: ClassSymbol): Contextual[Value] =
        """ Compute the outer value that corresponds to `tref.prefix`

           @param tref    The type whose prefix is to be evaluated.
           @param thisV   The value for `C.this` where `C` is represented by the parameter `klass`.
           @param klass   The enclosing class where the type `tref` is located.
        """
        log("Evaluating outer value of = " + tref.show + ", this = " + thisV.show, printer, (_: Value).show):
            cls = tref.classSymbol.asClass
            if tref.prefix == NoPrefix:
                enclosing = cls.owner.lexicallyEnclosingClass.asClass
                if enclosing.`is`(Flags.Package): #[ `cls` is top-level class ]# Bottom
                else: #[ `cls` is local class ]# resolveThis(enclosing, thisV, klass, elideObjectAccess = cls.isStatic)
            else if cls.isAllOf(Flags.JavaInterface): Bottom
            else: evalType(tref.prefix, thisV, klass, elideObjectAccess = cls.isStatic)

    open def printTraceWhenMultiple(trace: Trace)(using Context): String =
        if trace.toVector.size > 1:
            Trace.buildStacktrace(trace, "The mutable state is created through: " + System.lineSeparator())
        else: ""

    open val mutateErrorSet: mutable.Set[(ClassSymbol, ClassSymbol)] = mutable.Set.empty

    open def errorMutateOtherStaticObject(currentObj: ClassSymbol, scope: Scope)(using Trace, Context) =
        otherObj = scope.owner
        scope_trace = scope.getTrace
        if mutateErrorSet.add((currentObj, otherObj)):
            msg =
                s"Mutating {otherObj.show} during initialization of {currentObj.show}.\n" + "Mutating other static objects during the initialization of one static object is forbidden. " + Trace.show + printTraceWhenMultiple(scope_trace)

            report.warning(msg, Trace.position)

    open val readErrorSet: mutable.Set[(ClassSymbol, ClassSymbol)] = mutable.Set.empty

    open def errorReadOtherStaticObject(currentObj: ClassSymbol, scope: Scope)(using Trace, Context) =
        otherObj = scope.owner
        scope_trace = scope.getTrace
        if readErrorSet.add((currentObj, otherObj)):
            msg =
                "Reading mutable state of " + otherObj.show + " during initialization of " + currentObj.show + ".\n" + "Reading mutable state of other static objects is forbidden as it breaks initialization-time irrelevance. " + Trace.show + printTraceWhenMultiple(scope_trace)

            report.warning(msg, Trace.position)

    open def errorReadUninitializedField(obj: ObjectRef, field: Symbol)(using State.Data, Trace, Context): Unit =
        if State.isQuotaExhausted(obj):
            if not BestEffort:
                report.warning(
                    "Access uninitialized field of quota exhausted object " + field.show + ". " + Trace.show,
                    Trace.position
                )
        else: report.warning("Access uninitialized field " + field.show + ". " + Trace.show, Trace.position)
