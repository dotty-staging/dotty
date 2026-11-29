# scalajs: --skip
# (use of reflection)

object Test:
    def main(args: Array[String]): Unit =
        for f in Class.forName("Foo$").getDeclaredFields: println(f.getName)
