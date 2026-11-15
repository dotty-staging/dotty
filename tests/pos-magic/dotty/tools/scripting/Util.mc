# package dotty.tools.scripting
from java.nio.file import Path
from java.io import File
from dotty.tools.io import AbstractFileClassLoader
from dotty.tools.io.PlainFile import toPlainFile
from java.lang.reflect import Modifier, Method

object Util:
    def deleteFile(target: File): Unit =
        if target.isDirectory: for member in target.listFiles.toList: deleteFile(member)
        target.delete()
    end deleteFile

    def detectMainClassAndMethod(outDir: Path, jarVersion: String, classpathEntries: Seq[Path], srcFile: String): Either[Throwable, (String, Method)] =
        val classpathDirs = (classpathEntries :+ outDir).map(_.toPlainFile)
        val cl = AbstractFileClassLoader(classpathDirs, jarVersion, ClassLoader.getSystemClassLoader)

        def collectMainMethods(target: File, path: String): List[(String, Method)] =
            val nameWithoutExtension = target.getName.takeWhile(_ != ".")
            val targetPath = if path.nonEmpty: s"{path}.{nameWithoutExtension}" else: nameWithoutExtension
            if target.isDirectory:
                [membersMainMethod for packageMember in target.listFiles.toList for membersMainMethod in collectMainMethods(packageMember, targetPath)]
            else if target.getName.endsWith(".class"):
                val cls = cl.loadClass(targetPath)
                try:
                    val method = cls.getMethod("main", classOf[Array[String]])
                    if Modifier.isStatic(method.getModifiers): List((cls.getName, method)) else: Nil
                except java.lang.NoSuchMethodException: Nil
            else: Nil
        end collectMainMethods

        val mains =
            [method for file in outDir.toFile.listFiles.toList for method in collectMainMethods(file, "")]

        match mains:
        case Nil: Left(StringDriverException(s"No main methods detected for [{srcFile}]"))
        case _ :: _ :: _:
            Left:
                StringDriverException:
                    s"Internal error: Detected the following main methods:\n{mains.mkString("\n")}"
        case mainMethod :: Nil: Right(mainMethod)
    end detectMainClassAndMethod

    def pathsep: String = sys.props("path.separator").nn
end Util
