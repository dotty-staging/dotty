trait Suite:
    def run() = println("Suite")

trait SuiteMixin:
    val self: Suite
    def run(): Unit

trait BeforeAndAfterAll extends SuiteMixin:
    val self: Suite
    #[abstract]# override def run() = super.run()

class MySpec extends Suite, BeforeAndAfterAll

object Test:
    def main(args: Array[String]): Unit = (new MySpec).run()
