# scalajs: --skip

#############################################################################
# Enumerations
#############################################################################

object Test1:
    object WeekDays extends Enumeration:
        val Mon = Value
        val Tue = Value
        val Wed = Value
        val Thu = Value
        val Fri = Value
        val Sat = Value
        val Sun = Value

    def isWorkingDay(d: WeekDays.Value) = not (d == WeekDays.Sat or d == WeekDays.Sun)

    def run: Int =
        it = WeekDays.values `filter` (isWorkingDay)
        it.toList.length

object Test2:
    object ThreadState extends Enumeration:
        val New = Value("NEW")
        val Runnable = Value("RUNNABLE")
        val Blocked = Value("BLOCKED")
        val Waiting = Value("WAITING")
        val TimedWaiting = Value("TIMED_WAITING")
        val Terminated = Value("TERMINATED")

    def run: Int =
        it = [s for s in ThreadState.values if s.id != 0]
        it.toList.length

object Test3:
    object Direction extends Enumeration:
        val North = Value("North")
        val South = Value("South")
        val East = Value("East")
        val West = Value("West")

    def run: Int =
        it = [d for d in Direction.values if d.toString() `startsWith` "N"]
        it.toList.length

object Test4:
    object Direction extends Enumeration:
        val North = Value("North")
        val South = Value("South")
        val East = Value("East")
        val West = Value("West")

    def run: Int =
        dir = Direction.withName("North")
        assert(dir.toString == "North")
        try:
            Direction.withName("Nord")
            assert(False)
        except Exception as e: ()
        #[ do nothing ]#
        0

object Test5:
    object D1 extends Enumeration(0):
        val North = Value
        val South = Value
        val East = Value
        val West = Value

    object D2 extends Enumeration(-2):
        val North = Value
        val South = Value
        val East = Value
        val West = Value

    object WeekDays extends Enumeration:
        val Mon = Value
        val Tue = Value
        val Wed = Value
        val Thu = Value
        val Fri = Value
        val Sat = Value
        val Sun = Value

    def run: Unit =
        s1 = D1.ValueSet(D1.North, D1.East)
        s2 = D2.North + D2.East
        println(s1)
        println(s2)
        println(s1 + D1.West)
        println(s2 + D2.West)
        println(s1.toBitMask.map(_.toBinaryString).toList)
        println(s2.toBitMask.map(_.toBinaryString).toList)
        println(D1.ValueSet.fromBitMask(s1.toBitMask))
        println(D2.ValueSet.fromBitMask(s2.toBitMask))
        println(WeekDays.values.range(WeekDays.Tue, WeekDays.Sat))

object Test6:
    enum Color(val x: Int):
        case Green extends Color(3)
        case Red extends Color(2)
        case Violet extends Color(Green.x + Red.x)
        case RGB(xx: Int) extends Color(xx)

object SerializationTest:
    object Types extends Enumeration:
        val X = Value
        val Y = Value

    class A extends java.io.Serializable:
        val types = Types.values

    class B extends java.io.Serializable:
        val types = Set(Types.X, Types.Y)

    def serialize(obj: AnyRef) =
        baos = new java.io.ByteArrayOutputStream
        oos = new java.io.ObjectOutputStream(baos)
        oos.writeObject(obj)
        oos.close()
        bais = new java.io.ByteArrayInputStream(baos.toByteArray)
        ois = new java.io.ObjectInputStream(bais)
        prime = ois.readObject()
        ois.close()
        prime

    def run: Unit =
        serialize(new B)
        serialize(new A)

#############################################################################
# Test code

object Test:
    def check_success(name: String, closure: => Int, expected: Int): Unit =
        Console.print("test " + name)
        try:
            val actual: Int = closure
            if (actual == expected): Console.print(" was successful")
            else: Console.print(" failed: expected " + expected + ", found " + actual)
        except Throwable as exception:
            Console.print(" raised exception " + exception)
            exception.printStackTrace()
        Console.println

    def main(args: Array[String]): Unit =
        check_success("Test1", Test1.run, 5)
        check_success("Test2", Test2.run, 5)
        check_success("Test3", Test3.run, 1)
        check_success("Test4", Test4.run, 0)
        Console.println
        Test5.run
        Console.println
        SerializationTest.run
#############################################################################
