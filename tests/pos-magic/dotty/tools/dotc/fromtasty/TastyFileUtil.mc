# package dotty.tools.dotc
# package fromtasty
from dotty.tools.dotc.core.tasty import TastyClassName
from dotty.tools.dotc.core.StdNames.nme import EMPTY_PACKAGE
from dotty.tools.io import AbstractFile

object TastyFileUtil:
    def getClassPath(file: AbstractFile, fromBestEffortTasty: Boolean = False): Option[String] =
        """ Get the class path of a tasty file

            If
            ```scala
              package foo
              class Foo
            ```
            then `getClassPath("./out/foo/Foo.tasty") returns `Some("./out")`
        """
        getClassName(file, fromBestEffortTasty).map: className =>
            val `extension` = if (fromBestEffortTasty): ".betasty" else: ".tasty"
            val classInPath = className.replace(".", java.io.File.separator) + `extension`
            file.path.replace(classInPath, "")

    def getClassName(file: AbstractFile, withBestEffortTasty: Boolean = False): Option[String] =
        """ Get the class path of a tasty file

            If
            ```scala
              package foo
              class Foo
            ```
            then `getClassName("./out/foo/Foo.tasty") returns `Some("foo.Foo")`
        """
        assert(file.exists)
        assert(file.ext.isTasty or (withBestEffortTasty and file.ext.isBetasty))
        val bytes = file.toByteArray
        val names = new TastyClassName(bytes, file.ext.isBetasty).readName()
        names.map: (packageName, className) =>
            if packageName == EMPTY_PACKAGE: s"{className.lastPart.encode}"
            else: s"{packageName.encode}.{className.lastPart.encode}"
