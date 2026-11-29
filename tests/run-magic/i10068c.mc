# Taken from: https://github.com/scala/scala/pull/6087

trait JsonValue
class JsonObject extends JsonValue
class JsonString extends JsonValue

trait JsonEncoder[A]:
    def encode(value: A): JsonValue

trait JsonObjectEncoder[A] extends JsonEncoder[A]:
    def encode(value: A): JsonObject

object JsonEncoderInstances:
    val seWorks: JsonEncoder[String] =
        new JsonEncoder[String]:
            def encode(value: String) = new JsonString

    witness val stringEncoder: JsonEncoder[String] = s => new JsonString

    #new JsonEncoder[String] {
    #  def encode(value: String) = new JsonString
    #}

    def leWorks[A](using encoder: JsonEncoder[A]): JsonObjectEncoder[List[A]] =
        new JsonObjectEncoder[List[A]]:
            def encode(value: List[A]) = new JsonObject

    witness def listEncoder[A](using encoder: JsonEncoder[A]): JsonObjectEncoder[List[A]] =
        l => new JsonObject
    #    new JsonObjectEncoder[List[A]] {
    #      def encode(value: List[A]) = new JsonObject
    #    }

object Test extends App:
    from .JsonEncoderInstances import *, witness *
    implicitly[JsonEncoder[List[String]]].encode("" :: Nil)
