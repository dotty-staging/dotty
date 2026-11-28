# scalajs: --compliant-semantics

from java.io import IOException
from java.util.concurrent import TimeoutException

object IAE:
    def unapply(e: Exception): Option[String] =
        if (e.isInstanceOf[IllegalArgumentException] and e.getMessage != None): Some(e.getMessage)
        else: `None`

object EX extends Exception:
    val msg = "a"
    class InnerException extends Exception(msg)

trait ExceptionTrait extends Exception

trait TestTrait:
    type ExceptionType <: Exception

    def traitTest(): Unit =
        try: raise new IOException
        except ExceptionType: println("success 9.2")
        except: println("failed 9.2")

object Test extends TestTrait:
    type ExceptionType = IOException

    def main(args: Array[String]): Unit =
        var a: Int := 1
        try: raise new Exception("abc")
        except Exception: println("success 1")
        except: println("failed 1")
        try: raise new Exception("abc")
        except Exception as e: println("success 2")
        except: println("failed 2")
        try: raise new Exception("abc")
        except Throwable as _ex_ :
            match _ex_ :
            case (e: Exception) if e.getMessage == "abc": println("success 3")
            case _: println("failed 3")
        try: raise new Exception("abc")
        except Throwable as _ex_ :
            match _ex_ :
            case (e: Exception) if e.getMessage == "": println("failed 4")
            case _: println("success 4")
        try: raise EX
        except Throwable as EX: println("success 5")
        except: println("failed 5")
        try: raise new EX.InnerException
        except EX.InnerException: println("success 6")
        except: println("failed 6")
        try: raise new NullPointerException
        except NullPointerException | IOException: println("success 7")
        except: println("failed 7")
        try:
            raise:
                new ExceptionTrait:
                    pass
        except ExceptionTrait: println("success 8")
        except: println("failed 8")
        try: raise new IOException
        except ExceptionType: println("success 9.1")
        except: println("failed 9.1")
        traitTest()  # test 9.2

        def testThrow(throwIt: => Unit): Unit =
            try: throwIt
            except Throwable as _ex_ :
                match _ex_ :
                # These cases will be compiled as catch cases
                case (e: NullPointerException): println("NullPointerException")
                case (e: IndexOutOfBoundsException): println("IndexOutOfBoundsException")
                case (_: NoSuchElementException): println("NoSuchElementException")
                case (_: EX.InnerException): println("InnerException")
                # All the following will be compiled as a match
                case IAE(msg): println("IllegalArgumentException: " + msg)
                case (_: ExceptionTrait): println("ExceptionTrait")
                case (e: IOException) if e.getMessage == None: println("IOException")
                case (_: NullPointerException) | (_: IOException): println("NullPointerException | IOException")
                #        case `a`                                     => println("`a`")
                case EX: println("EX")
                case (e: IllegalArgumentException): println("IllegalArgumentException")
                case (_: ClassCastException): println("ClassCastException")
                case _: raise

        testThrow(raise new IllegalArgumentException("abc"))
        testThrow(raise new IllegalArgumentException)
        testThrow(raise new IOException("abc"))
        testThrow(raise new NoSuchElementException)
        testThrow(raise EX)
        testThrow(raise new EX.InnerException)
        testThrow(raise new NullPointerException)
        testThrow:
            raise:
                new ExceptionTrait:
                    pass
        testThrow(raise a.asInstanceOf[Throwable])
        try:
            testThrow(raise new TimeoutException)
            println("TimeoutException did not escape")
        except TimeoutException: println("TimeoutException escaped")
