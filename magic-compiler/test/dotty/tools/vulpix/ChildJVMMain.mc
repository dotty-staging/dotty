# package dotty.tools.vulpix
from java.io import BufferedReader, File, InputStreamReader
from java.net import URL, URLClassLoader
from java.lang.reflect import Modifier
from java.util import ArrayList

object ChildJVMMain:
    val MessageStart = "##THIS IS THE START FOR ME, HELLO##"
    val MessageEnd = "##THIS IS THE END FOR ME, GOODBYE##"

    def runMain(dir: String): Unit =
        def meth =
            jcp = System.getProperty("java.class.path")
            sep = File.pathSeparator
            System.setProperty("java.class.path", if jcp == None: dir else: dir + sep + jcp)

            loader =
                cp = ArrayList[URL]()
                paths = dir.split(sep)
                for path in paths: cp.add(File(path).toURI().toURL())
                urls = cp.toArray(Array.ofDim[URL](cp.size))
                URLClassLoader(urls)

            cls = mainClass(loader, dir.split(sep).head)
            (cls, cls.getMethod("main", classOf[Array[String]]))
        end meth

        val (cls, m) =
            try: meth
            except Throwable as t:
                # Include the failure stack trace to the test output
                System.out.println(MessageStart)
                t.printStackTrace()
                raise t
        System.out.println(MessageStart)
        # Access the object only now, since initializing it can print output
        receiver = if Modifier.isStatic(m.getModifiers): None else: cls.getField("MODULE$").get(None)
        m.invoke(receiver, Array.empty[String])

    private def mainClass(loader: ClassLoader, outDir: String): Class[?] =
        """ The class that defines the `main` method to run. Normally this is the top-level
            class `Test` with its static `main`. But a Magic source file defines a module named
            after the file, so an `object Test` in it is compiled to a nested object
            `<module>$Test$` without a static forwarder. If there is no top-level `Test`,
            look for such an object in the output directory `outDir`.
        """
        try: loader.loadClass("Test")
        except ClassNotFoundException as ex:
            nested =
                [file.stripSuffix(".class") for files in Option(File(outDir).list()).toList for file in files if file.endsWith("$Test$.class") for module = file.stripSuffix("$Test$.class") if files.contains(s"{module}.class")]

            match nested:
            case name :: Nil: loader.loadClass(name)
            case _: raise ex

    def main(args: Array[String]): Unit =
        inline def savingSystem[T](inline body: => T): T =
            savedIn = System.`in`
            savedOut = System.out
            savedErr = System.err
            try: body
            finally:
                System.setIn(savedIn)
                System.setOut(savedOut)
                System.setErr(savedErr)

        stdin = BufferedReader(InputStreamReader(System.`in`))
        while True:
            savingSystem(runMain(stdin.readLine()))
            println(MessageEnd)
