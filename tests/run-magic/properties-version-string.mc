# scalajs: --skip
object Test:
    def main(args: Array[String]): Unit =
        v = scala.util.Properties.versionNumberString
        assert(v.nonEmpty and v.startsWith("3."))
