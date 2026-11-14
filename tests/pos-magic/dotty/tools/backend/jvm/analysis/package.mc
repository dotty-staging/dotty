#[
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
]#

# package dotty.tools.backend.jvm
#[
object Test {
  val overwrite: Option[String] = null

  @noinline def serialize(o: AnyRef): String = null

  @noinline def deserialize(string: String): AnyRef = null

  @inline def checkRoundTrip[T <: AnyRef](instance: T)(f: T => AnyRef) {
    val result = serialize(instance)
    val reconstituted = deserialize(result).asInstanceOf[T]
    assert(f(instance) == f(reconstituted), (f(instance), f(reconstituted)))
  }

  @inline def check[T <: AnyRef](instance: => T)(prevResult: String, f: T => AnyRef = (x: T) => x) {
    // pattern match to introduce a lot of control flow, i.e., a lot of frame merges
    overwrite match {
      case Some(f) =>
      case None =>
        checkRoundTrip(instance)(f)
        assert(f(deserialize(prevResult).asInstanceOf[T]) == f(instance), instance)
        assert(prevResult == "res", instance)
    }
  }

  // @inline def fun[T <: AnyRef](instance: => T) = (x: T) => x

  def testMain(): Unit = {
    // every call to check creates quite a number of locals, and also quite a number of aliases
    // of the same value (x1). First of all, the default argument call is expanded as below. Then
    // method check is inlined, and within the body of check, checkRoundTrip and assert have
    // already been inlined as well.

    // {
    //   val x1 = () => ""
    //   val x2 = fun(x1())  // the compiler optimizes this: instead of passing `() => x1()`, it just passes x1
    //   check(x1())("", x2) // same here for x1
    // }

    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 5
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 10
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 15
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 20
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 25
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 30
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 35
    check("")("")
    check("")("")
    check("")("")
    check("")("")
    check("")("") // 40
    // check("")("")
    // check("")("")
    // check("")("")
    // check("")("")
    // check("")("") // 45
    // check("")("")
    // check("")("")
    // check("")("")
    // check("")("")
    // check("")("") // 50
    // check("")("")
    // check("")("")
    // check("")("")
    // check("")("")
    // check("")("") // 55

    // 1000 bytecode instructions, 0 locals
    // println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10)); println((1,2,3,4,5,6,7,8,9,10));
  }

  def timed[T](f: => T): T = {
    val start = System.nanoTime()
    val r = f
    val nanos = System.nanoTime() - start
    println(s"took ${nanos/1000000}ms")
    r
  }

  def main(args: Array[String]): Unit = {
    import scala.tools.nsc.backend.jvm._
    val cn = AsmUtils.readClass("/Users/luc/scala/scala/sandbox/Test$.class")
    import scala.collection.convert.decorateAsScala._
    val m = cn.methods.iterator.asScala.find(_.name == "testMain").head

    println(s"${m.instructions.size} instructions - ${m.maxLocals} locals")

    val a = new analysis.NullnessAnalyzer
    a.analyze(cn.name, m) // warm up

    analysis.AliasingFrame.reset()
    timed(a.analyze(cn.name, m))
    analysis.AliasingFrame.timers foreach println

    println("---")

    // NOTE: if we don't run nullness analysis above (comment it out), then the BasicValue
    // analysis runs 3.5x faster. Most likely because the call to Interpreter.merge inside
    // Frame.merge is no longer megamorphic.

    import org.objectweb.asm.tree.analysis._
    val ba = new Analyzer(new BasicInterpreter)
    ba.analyze(cn.name, m) // warm up

    timed(ba.analyze(cn.name, m))

    println("---")

    timed(a.analyze(cn.name, m))
  }
}
]#
object analysis:
    "Summary on the ASM analyzer framework\n--------------------------------------\n\nValue\n - Abstract, needs to be implemented for each analysis.\n - Represents the desired information about local variables and stack values, for example:\n   - Is this value known to be null / not null?\n   - What are the instructions that could potentially have produced this value?\n\nInterpreter\n - Abstract, needs to be implemented for each analysis. Sometimes one can subclass an existing\n   interpreter, e.g., SourceInterpreter or BasicInterpreter.\n - Multiple abstract methods that receive an instruction and the instruction's input values, and\n   return a value representing the result of that instruction.\n   - Note: due to control flow, the interpreter can be invoked multiple times for the same\n     instruction, until reaching a fixed point.\n - Abstract `merge` function that computes the least upper bound of two values. Used by\n   Frame.merge (see below).\n\nFrame\n - Can be used directly for many analyses, no subclass required.\n - Every frame has an array of values: one for each local variable and for each stack slot.\n   - A `top` index stores the index of the current stack top\n   - NOTE: for a size-2 local variable at index i, the local variable at i+1 is set to an empty\n     value. However, for a size-2 value at index i on the stack, the value at i+1 holds the next\n     stack value. IMPORTANT: this is only the case in ASM's analysis framework, not in bytecode.\n     See comment below.\n - Defines the `execute(instruction)` method.\n   - executing mutates the state of the frame according to the effect of the instruction\n     - pop consumed values from the stack\n     - pass them to the interpreter together with the instruction\n     - if applicable, push the resulting value on the stack\n - Defines the `merge(otherFrame)` method\n   - called by the analyzer when multiple control flow paths lead to an instruction\n     - the frame at the branching instruction is merged into the current frame of the\n       instruction (held by the analyzer)\n     - mutates the values of the current frame, merges all values using interpreter.merge.\n\nAnalyzer\n  - Stores a frame for each instruction\n  - `merge` function takes an instruction and a frame, merges the existing frame for that instr\n    (from the frames array) with the new frame passed as argument.\n    if the frame changed, puts the instruction on the work queue (fixpoint).\n  - initial frame: initialized for first instr by calling interpreter.new[...]Value\n    for each slot (locals and params), stored in frames[firstInstr] by calling `merge`\n  - work queue of instructions (`queue` array, `top` index for next instruction to analyze)\n  - analyze(method): simulate control flow. while work queue non-empty:\n    - copy the state of `frames[instr]` into a local frame `current`\n    - call `current.execute(instr, interpreter)`, mutating the `current` frame\n    - if it's a branching instruction\n      - for all potential destination instructions\n        - merge the destination instruction frame with the `current` frame\n          (this enqueues the destination instr if its frame changed)\n      - invoke `newControlFlowEdge` (see below)\n  - the analyzer also tracks active exception handlers at each instruction\n  - the empty method `newControlFlowEdge` can be overridden to track control flow if required\n\n\nMaxLocals and MaxStack\n----------------------\n\nAt the JVM level, long and double values occupy two slots, both as local variables and on the\nstack, as specified in the JVM spec 2.6.2:\n  \"At any point in time, an operand stack has an associated depth, where a value of type long or\n   double contributes two units to the depth and a value of any other type contributes one unit.\"\n\nFor example, a method\n  class A { def f(a: Long, b: Long) = a + b }\nhas MAXSTACK=4 in the classfile. This value is computed by the ClassWriter / MethodWriter when\ngenerating the classfile (we always pass COMPUTE_MAXS to the ClassWriter).\n\nFor running an ASM Analyzer, long and double values occupy two local variable slots, but only\na single slot on the call stack, as shown by the following snippet:\n\n  import backend.jvm.*\n  import backend.jvm.opt.ByteCodeUtils.*\n  import scala.collection.convert.decorateAsScala.*\n  import org.objectweb.asm.tree.analysis.*\n\n  val cn = AsmUtils.readClass(\"/Users/luc/scala/scala/sandbox/A.class\")\n  val m = cn.methods.iterator.asScala.find(_.name == \"f\").head\n\n  // the value is read from the classfile, so it's 4\n  println(s\"maxLocals: \\${m.maxLocals}, maxStack: \\${m.maxStack}\") // maxLocals: 5, maxStack: 4\n\n  // we can safely set it to 2 for running the analyzer.\n  m.maxStack = 2\n\n  val a = new Analyzer(new BasicInterpreter)\n  a.analyze(cn.name, m)\n  val addInsn = m.instructions.iterator.asScala.find(_.getOpcode == 97).get // LADD Opcode\n  val addFrame = a.frameAt(addInsn, m)\n\n  addFrame.getStackSize // 2: the two long values only take one slot each\n  addFrame.getLocals    // 5: this takes one slot, the two long parameters take 2 slots each\n\n\nWhile running the optimizer, we need to make sure that the `maxStack` value of a method is\nlarge enough for running an ASM analyzer. We don't need to worry if the value is incorrect in\nthe JVM perspective: the value will be re-computed and overwritten in the ClassWriter.\n\n\nLessons learnt while benchmarking the alias tracking analysis\n-------------------------------------------------------------\n\nProfiling\n - Use YourKit for finding hotspots (cpu profiling). when it comes to drilling down into the details\n   of a hotspot, don't pay too much attention to the percentages / time counts.\n - Should also try other profilers.\n - Use timers. When a method showed up as a hotspot, I added a timer around that method, and a\n   second one within the method to measure specific parts. The timers slow things down, but the\n   relative numbers show what parts of a method are slow.\n\nASM analyzer insights\n - The time for running an analysis depends on the number of locals and the number of instructions.\n   Reducing the number of locals helps speeding up the analysis: there are less values to\n   merge when merging to frames.\n   See also https://github.com/scala/scala-dev/issues/47\n - The common hot spot of an ASM analysis is Frame.merge, for example in producers / consumers.\n - For nullness analysis the time is spent as follows\n   - 20% merging nullness values. this is as expected: for example, the same absolute amount of\n     time is spent in merging BasicValues when running a BasicInterpreter.\n   - 50% merging alias sets. i tried to optimize what i could out of this.\n   - 20% is spent creating new frames from existing ones, see comment on AliasingFrame.init.\n - The implementation of Frame.merge (the main hot spot) contains a megamorphic callsite to\n   `interpreter.merge`. This can be observed easily by running a test program that either runs\n   a BasicValue analysis only, versus a program that first runs a nullness analysis and then\n   a BasicValue. In an example, the time for the BasicValue analysis goes from 519ms to 1963ms,\n   a 3.8x slowdown.\n - I added counters to the Frame.merge methods for nullness and BasicValue analysis. In the\n   examples I benchmarked, the number of merge invocations was always exactly the same.\n   It would probably be possible to come up with an example where alias set merging forces\n   additional analysis rounds until reaching the fixpoint, but I did not observe such cases.\n\nTo benchmark an analysis, instead of benchmarking analysis while it runs in the compiler\nbackend, one can easily run it from a separate program (or the repl). The bytecode to analyze\ncan simply be parsed from a classfile. See example at the end of this comment.\n\n\nNullness Analysis in Miguel's Optimizer\n---------------------------------------\n\nMiguel implemented alias tracking for nullness analysis differently [1]. Remember that every\nframe has an array of values. Miguel's idea was to represent aliasing using reference equality\nin the values array: if two entries in the array point to the same value object, the two entries\nare aliases in the frame of the given instruction.\n\nWhile this idea seems elegant at first sight, Miguel's implementation does not merge frames\ncorrectly when it comes to aliasing. Assume in frame 1, values (a, b, c) are aliases, while in\nframe 2 (a, b) are aliases. When merging the second into the first, we have to make sure that\nc is removed as an alias of (a, b).\n\nIt would be possible to implement correct alias set merging in Miguel's approach. However, frame\nmerging is the main hot spot of analysis. The computational complexity of implementing alias set\nmerging by traversing the values array and comparing references is too high. The concrete\nalias set representation that is used in the current implementation (see class AliasingFrame)\nmakes alias set merging more efficient.\n\n[1] `NullnessPropagator.java` on the `opt/rebase` branch of the scala-opt/scala fork (no longer online)\n\n\nComplexity and scaling of analysis\n----------------------------------\n\nThe time complexity of a data flow analysis depends on:\n\n  - The size of the method. The complexity factor is linear (assuming the number of locals and\n    branching instructions remains constant). The main analysis loop runs through all\n    instructions of a method once. Instructions are only re-enqueued if a control flow merge\n    changes the frame at some instruction.\n\n  - The branching instructions. When a second (third, ..) control flow edge arrives at an\n    instruction, the existing frame at the instruction is merged with the one computed on the\n    new branch. If the merge function changes the existing frame, the instruction is enqueued\n    for another analysis. This results in a merge operation for the successors of the\n    instruction.\n\n  - The number of local variables. The hot spot of analysis is frame merging. The merge function\n    iterates through the values in the frame (locals and stack values) and merges them.\n\nI measured the running time of an analysis for two examples:\n  - Keep the number of locals and branching instructions constant, increase the number of\n    instructions. The running time grows linearly with the method size.\n  - Increase the size and number of locals in a method. The method size and number of locals\n    grow in the same pace. Here, the running time increase is polynomial. It looks like the\n    complexity is be #instructions * #locals^2 (see below).\n\nI measured nullness analysis (which tracks aliases) and a SimpleValue analysis. Nullness runs\nroughly 5x slower (because of alias tracking) at every problem size - this factor doesn't change.\n\nThe numbers below are for nullness. Note that the last column is constant, i.e., the running\ntime is proportional to #ins * #loc^2. Therefore we use this factor when limiting the maximal\nmethod size for running an analysis.\n\n  #insns    #locals    time (ms)       time / #ins * #loc^2 * 10^6\n  1305      156        34              1.07\n  2610      311        165             0.65\n  3915      466        490             0.57\n  5220      621        1200            0.59\n  6525      776        2220            0.56\n  7830      931        3830            0.56\n  9135      1086       6570            0.60\n  10440     1241       9700            0.60\n  11745     1396       13800           0.60\n\nAs a second experiment, nullness analysis was run with varying #insns but constant #locals.\nThe last column shows linear complexity with respect to the method size (linearOffset = 2279):\n\n  #insns     #locals     time (ms)    (time + linearOffset) / #insns\n  5220       621         1090         0.645\n  6224       621         1690         0.637\n  7226       621         2280         0.630\n  8228       621         2870         0.625\n  9230       621         3530         0.629\n  10232      621         4130         0.626\n  11234      621         4770         0.627\n  12236      621         5520         0.637\n  13238      621         6170         0.638\n\n\nWhen running a BasicValue analysis, the complexity observation is the same (time is proportional\nto #ins * #loc^2).\n\n\nProducer/consumer analysis and the analysis budget\n--------------------------------------------------\n\nThe model above misses SourceValue (producer/consumer) analysis, where values are producer sets\nthat grow at control flow joins, especially exception handlers. Nested try/finally after inlining\n(e.g. `Using.resources`) can take hundreds of milliseconds while passing the `opt.Limits` checks.\n\nSo a SourceValue analysis charges its merge work to a per-method `AnalysisBudget`\n(`-Yopt-analysis-budget`); once spent, the method's remaining analysis-based optimizations are\nskipped. Unlike a timeout this is deterministic. `Limits` remains a cheap upfront gate.\n\n\nMeasuring analysis execution time\n---------------------------------\n\nSee code below."
