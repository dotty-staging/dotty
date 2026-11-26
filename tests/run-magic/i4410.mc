object Test:
    val a =
        try: None.asInstanceOf[Nothing]
        except Throwable as _ex_ :
            match _ex_ :
            case (e: ClassCastException) if e.getMessage == "Cannot cast to scala.Nothing": () #[ As expected ]#
            case _: raise

    def main(args: Array[String]): Unit = ()
