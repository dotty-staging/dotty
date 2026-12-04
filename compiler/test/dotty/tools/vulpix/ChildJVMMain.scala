package dotty.tools.vulpix

import java.io.{BufferedReader, File, InputStreamReader}
import java.net.{URL, URLClassLoader}
import java.lang.reflect.Modifier
import java.util.ArrayList

object ChildJVMMain:
  val MessageStart = "##THIS IS THE START FOR ME, HELLO##"
  val MessageEnd = "##THIS IS THE END FOR ME, GOODBYE##"

  def runMain(dir: String): Unit = {
    def meth =
      val jcp = System.getProperty("java.class.path")
      val sep = File.pathSeparator
      System.setProperty("java.class.path", if jcp == null then dir else dir + sep + jcp)

      val loader =
        val cp = ArrayList[URL]()
        val paths = dir.split(sep)
        for path <- paths do
          cp.add(File(path).toURI().toURL())
        val urls = cp.toArray(Array.ofDim[URL](cp.size))
        URLClassLoader(urls)

      val cls = mainClass(loader, dir.split(sep).head)
      (cls, cls.getMethod("main", classOf[Array[String]]))
    end meth
    val (cls, m) =
      try meth
      catch case t =>
        // Include the failure stack trace to the test output
        System.out.println(MessageStart)
        t.printStackTrace()
        throw t
    System.out.println(MessageStart)
    // Access the object only now, since initializing it can print output
    val receiver = if Modifier.isStatic(m.getModifiers) then null else cls.getField("MODULE$").get(null)
    m.invoke(receiver, Array.empty[String])
  }

  /** The class that defines the `main` method to run. Normally this is the top-level
   *  class `Test` with its static `main`. But a Magic source file defines a module named
   *  after the file, so an `object Test` in it is compiled to a nested object
   *  `<module>$Test$` without a static forwarder. If there is no top-level `Test`,
   *  look for such an object in the output directory `outDir`.
   */
  private def mainClass(loader: ClassLoader, outDir: String): Class[?] =
    try loader.loadClass("Test")
    catch case ex: ClassNotFoundException =>
      val nested =
        for
          files <- Option(File(outDir).list()).toList
          file <- files
          if file.endsWith("$Test$.class")
          module = file.stripSuffix("$Test$.class")
          if files.contains(s"$module.class")
        yield file.stripSuffix(".class")
      nested match
        case name :: Nil => loader.loadClass(name)
        case _ => throw ex

  def main(args: Array[String]): Unit = {
    inline def savingSystem[T](inline body: => T): T =
      val savedIn  = System.in
      val savedOut = System.out
      val savedErr = System.err
      try body
      finally
        System.setIn(savedIn)
        System.setOut(savedOut)
        System.setErr(savedErr)
    val stdin = BufferedReader(InputStreamReader(System.in))
    while true do
      savingSystem:
        runMain(stdin.readLine())
      println(MessageEnd)
  }
