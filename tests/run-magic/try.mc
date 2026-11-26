object Test extends AnyRef, App:
    val x = 1

    def try1 =
        Console.print("1 + 1 = ")
        Console.println:
            1 + local:
                try: x
                except Error: 1

    def try2 =
        Console.print("1 + 1 = ")
        Console.println:
            local:
                try: x
                except Error: 1
            + local:
                try: x
                except Error: 1

    var n := 0

    def try3 =
        Console.print("1 + 1 = ")

        x =
            try: 1
            except Error as e: 1

        self.n :=
            try: 1
            except Error as e: 1
        Console.println(x + n)

    var inst: AnyRef := None

    def try4 =  #new String();
        if (inst == None):
            inst :=
                try: ""
                except Throwable:
                    cs = "aaa"
                    if (cs.length() > 0): ""  #new String();
                    else:
                        raise new Error("fatal error")
                        None

    def try5 =
        try:
            Console.print("1 + 1 = ")
            try:
                if (True): sys.error("exit")
                1 + 1
                ()
            except Throwable:
                Console.println("2")
                sys.error("for good")
            Console.println("a")
        except Throwable: ()

    class A:
        private val result =
            y =
                try: x
                except Error: 1

            x + y

        Console.print("1 + 1 = ")
        Console.println(result)

    # ticket #981
    def try6: Unit =
        class SekwencjaArray:
            def get = None

        var sekw: SekwencjaArray :=
            try: None
            except Throwable: None

        new AnyRef:
            def getValueAt(row: Int, col: Int) = sekw.get

    #[
      def finally1 = {
        Console.print("1 + 1 = ");
        Console.println(1 + (
          try {
            x
          } finally {
            ()
          }
        ));
      }

    ]#

    try1
    try2
    try3
    try4
    try5
    try6
    Console.println
    new A
    ()
