# causes VerifyError with scala-2.5.1

object Test extends App:
    def bad(): Unit =
        try: 1
        except Throwable as e: ()
        finally:
            try: ()
            except Throwable as e: ()
        1

    bad()
