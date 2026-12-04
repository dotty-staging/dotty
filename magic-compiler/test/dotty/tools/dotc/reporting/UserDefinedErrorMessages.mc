# package dotty.tools
# package dotc
# package reporting
from .messages import TypeMsg
from .dotty.tools.dotc.core.Contexts import Context
from .org.junit.Assert import *
from .org.junit import Test

class UserDefinedErrorMessages extends ErrorMessagesTest:
    @Test def userDefinedImplicitAmbiguous1 =
        checkMessagesAfter("typer")("\n        |object Test {\n        |  trait =!=[C, D]\n        |\n        |  implicit def neq[E, F] : E =!= F = null\n        |\n        |  @annotation.implicitAmbiguous(\"Could not prove ${J} =!= ${J}\")\n        |  implicit def neqAmbig1[G, H, J] : J =!= J = null\n        |  implicit def neqAmbig2[I] : I =!= I = null\n        |\n        |  implicitly[Int =!= Int]\n        |}\n      ".stripMargin).expect: (itcx, messages) =>
            witness val given_Context: Context = itcx
            assertMessageCount(1, messages)
            val (m: TypeMsg) :: Nil = (messages: @unchecked)
            assertEquals(m.message, "Could not prove Int =!= Int")

    @Test def userDefinedImplicitAmbiguous2 =
        checkMessagesAfter("typer")("\n        |object Test {\n        |  trait =!=[C, D]\n        |\n        |  implicit def neq[E, F] : E =!= F = null\n        |\n        |  implicit def neqAmbig1[G, H, J] : J =!= J = null\n        |  @annotation.implicitAmbiguous(\"Could not prove ${I} =!= ${I}\")\n        |  implicit def neqAmbig2[I] : I =!= I = null\n        |\n        |  implicitly[Int =!= Int]\n        |}\n      ".stripMargin).expect: (itcx, messages) =>
            witness val given_Context: Context = itcx
            assertMessageCount(1, messages)
            val (m: TypeMsg) :: Nil = (messages: @unchecked)
            assertEquals(m.message, "Could not prove Int =!= Int")

    @Test def userDefinedImplicitAmbiguous3 =
        checkMessagesAfter("typer")("\n        |object Test {\n        |  trait =!=[C, D]\n        |\n        |  implicit def neq[E, F] : E =!= F = null\n        |\n        |  @annotation.implicitAmbiguous(\"Could not prove ${J} =!= ${J}\")\n        |  implicit def neqAmbig1[G, H, J] : J =!= J = null\n        |  @annotation.implicitAmbiguous(\"Could not prove ${I} =!= ${I}\")\n        |  implicit def neqAmbig2[I] : I =!= I = null\n        |\n        |  implicitly[Int =!= Int]\n        |}\n      ".stripMargin).expect: (itcx, messages) =>
            witness val given_Context: Context = itcx
            assertMessageCount(1, messages)
            val (m: TypeMsg) :: Nil = (messages: @unchecked)
            assertEquals(m.message, "Could not prove Int =!= Int")

    @Test def userDefinedImplicitAmbiguous4 =
        checkMessagesAfter("typer")("\n        |class C {\n        |  import scala.language.implicitConversions\n        |  @annotation.implicitAmbiguous(\"msg A=${A}\")\n        |  implicit def f[A](x: Int): String = \"f was here\"\n        |  implicit def g(x: Int): String = \"f was here\"\n        |  def test: Unit = {\n        |    implicitly[Int => String]\n        |  }\n        |}\n      ".stripMargin).expect: (itcx, messages) =>
            witness val given_Context: Context = itcx
            assertMessageCount(1, messages)
            val (m: TypeMsg) :: Nil = (messages: @unchecked)
            assertEquals(m.message, "msg A=Any")

    @Test def userDefinedImplicitAmbiguous5 =
        checkMessagesAfter("typer")("\n        |class C {\n        |  @annotation.implicitAmbiguous(\"msg A=${A}\")\n        |  implicit def f[A](implicit x: String): Int = 1\n        |  implicit def g(implicit x: String): Int = 2\n        |  def test: Unit = {\n        |    implicit val s: String = \"Hello\"\n        |    implicitly[Int]\n        |  }\n        |}\n      ".stripMargin).expect: (itcx, messages) =>
            witness val given_Context: Context = itcx
            assertMessageCount(1, messages)
            val (m: TypeMsg) :: Nil = (messages: @unchecked)
            assertEquals(m.message, "msg A=Any")
