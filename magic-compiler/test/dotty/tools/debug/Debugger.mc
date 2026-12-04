# package dotty.tools.debug
from .com.sun.jdi import *
from .com.sun.jdi.event import *
from .com.sun.jdi.request import *
from java.lang.ref import Reference
from java.util.concurrent import LinkedBlockingQueue
from java.util.concurrent import TimeUnit
from java.util.concurrent.atomic import AtomicReference
from scala.concurrent.duration import Duration
from scala.jdk.CollectionConverters import *
from java.util.concurrent import TimeoutException

class Debugger(vm: VirtualMachine, evaluator: ExpressionEvaluator, maxDuration: Duration, verbose: Boolean):
    # For some JDI events that we receive, we wait for client actions.
    # Example: On a BreakpointEvent, the client may want to inspect frames and variables, before it
    # decides to step in or continue.
    private val pendingEvents = new LinkedBlockingQueue[Event]
    # When the debuggee is evaluating an expression coming from the debugger
    # we should resume the thread after each BreakpointEvent
    private var isEvaluating := False
    # Internal event subscriptions, to react to JDI events
    # Example: add a Breakpoint on a ClassPrepareEvent
    private val eventSubs = new AtomicReference(List.empty[PartialFunction[Event, Unit]])
    private val eventListener = startListeningVM()

    def configureBreakpoint(className: String, line: Int): Unit =
        vm.classesByName(className).asScala.foreach(addBreakpoint(_, line))
        # watch class preparation and add breakpoint when the class is prepared
        request = vm.eventRequestManager.createClassPrepareRequest
        request.addClassFilter(className)
        subscribe:
            case (e: ClassPrepareEvent) if e.request == request: addBreakpoint(e.referenceType, line)
        request.enable()

    def `break`(): ThreadReference =
        receiveEvent:
            case (e: BreakpointEvent): e.thread

    def `continue`(thread: ThreadReference): Unit = thread.resume()

    open def next(thread: ThreadReference): ThreadReference =
        stepAndWait(thread, StepRequest.STEP_LINE, StepRequest.STEP_OVER)

    def step(thread: ThreadReference): ThreadReference =
        stepAndWait(thread, StepRequest.STEP_LINE, StepRequest.STEP_INTO)

    def evaluate(expression: String, thread: ThreadReference): Either[String, String] =
        try:
            isEvaluating := True
            evaluator.evaluate(expression, thread)
        finally: isEvaluating := False

    def dispose(): Unit =
        """ stop listening and disconnect debugger"""
        eventListener.interrupt()
        vm.dispose()

    private def addBreakpoint(refType: ReferenceType, line: Int): Unit =
        try:
            for location in refType.locationsOfLine(line).asScala:
                if verbose: println(s"Adding breakpoint in {location}")
                breakpoint = vm.eventRequestManager.createBreakpointRequest(location)
                # suspend only the thread which triggered the event
                breakpoint.setSuspendPolicy(EventRequest.SUSPEND_EVENT_THREAD)
                # let's enable the breakpoint and forget about it
                # we don't need to store it because we never remove any breakpoint
                breakpoint.enable()
        except AbsentInformationException as e:
            if verbose: println(s"AbsentInformationException on {refType}")

    private def stepAndWait(thread: ThreadReference, size: Int, depth: Int): ThreadReference =
        request = vm.eventRequestManager.createStepRequest(thread, size, depth)
        request.enable()
        thread.resume()

        # Because our debuggee is mono-threaded, we don't check that `e.request` is our step request.
        # Indeed there can be only one step request per thread at a time.
        newThreadRef =
            receiveEvent:
                case (e: StepEvent): e.thread

        request.disable()
        newThreadRef

    private def subscribe(f: PartialFunction[Event, Unit]): Unit = eventSubs.updateAndGet(f :: _)

    private def startListeningVM(): Thread =
        thread =
            Thread: () =>
                var isAlive := True
                try:
                    while isAlive:
                        eventSet = vm.eventQueue.remove()
                        subscriptions = eventSubs.get
                        var shouldResume := True
                        for event in eventSet.iterator.asScala.toSeq:
                            if verbose: println(formatEvent(event))
                            for f in subscriptions:
                                if f.isDefinedAt(event): f(event)
                            match event:
                            case (e: (BreakpointEvent | StepEvent)):
                                if not isEvaluating:
                                    shouldResume := False
                                    pendingEvents.put(e)
                            case (_: VMDisconnectEvent): isAlive := False
                            case _: ()
                        if shouldResume: eventSet.resume()
                except InterruptedException: ()

        thread.start()
        thread
    end startListeningVM

    private def receiveEvent[T](f: PartialFunction[Event, T]): T =
        # poll repeatedly until we get an event that matches the partial function or a timeout
        Iterator.continually(pendingEvents.poll(maxDuration.toMillis, TimeUnit.MILLISECONDS)).map(e => if (e == None): raise new TimeoutException else: e).collect(f).next()

    private def formatEvent(event: Event): String =
        match event:
        case (e: ClassPrepareEvent): s"{e} {e.referenceType}"
        case e: e.toString

object Debugger:
    # The socket JDI connector
    private val connector =
        Bootstrap.virtualMachineManager.attachingConnectors.asScala.find(_.getClass.getName == "com.sun.tools.jdi.SocketAttachingConnector").get

    def apply(jdiPort: Int, expressionEvaluator: ExpressionEvaluator, maxDuration: Duration, verbose: Boolean = False): Debugger =
        arguments = connector.defaultArguments()
        arguments.get("hostname").setValue("localhost")
        arguments.get("port").setValue(jdiPort.toString)
        arguments.get("timeout").setValue(maxDuration.toMillis.toString)
        vm = connector.attach(arguments)
        new Debugger(vm, expressionEvaluator, maxDuration, verbose)
