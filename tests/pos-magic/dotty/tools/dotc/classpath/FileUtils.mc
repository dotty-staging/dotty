#[
 * Copyright (c) 2014 Contributor. All rights reserved.
]#
# package dotty.tools
# package dotc.classpath
import java.io.File as JFile
from dotty.tools.io import AbstractFile, FileExtension

private object FileUtils:
    """Common methods related to Java files and abstract files used in the context of classpath"""
    extension (file: AbstractFile):
        def isPackage: Boolean = file.isDirectory and mayBeValidPackage(file.name)

        def isClassContainer: Boolean = file.isDirectory or file.ext.isJarOrZip
        """ Does this abstract file represent something which can contain classfiles?"""

        def hasSiblingTasty: Boolean =
            """Returns if there is an existing sibling `.tasty` file."""
            assert(file.ext.isClass, s"non-class: {file}")
            file.resolveSibling(ClassPath.classNameToTasty(file.name)) != None

    extension (file: JFile):
        def isPackage: Boolean = file.isDirectory and mayBeValidPackage(file.getName)
        def isClass: Boolean = file.isFile and hasClassExtension
        def hasClassExtension: Boolean = file.getName.endsWith(FileExtension.Class.withDot)
        def isTasty: Boolean = file.isFile and file.getName.endsWith(FileExtension.Tasty.withDot)

        def isBestEffortTasty: Boolean =
            file.isFile and file.getName.endsWith(FileExtension.Betasty.withDot)

        def hasSiblingTasty: Boolean =
            """Returns if there is an existing sibling `.tasty` file."""
            assert(file.hasClassExtension, s"non-class: {file}")
            val path = file.toPath
            val tastyPath = path.resolveSibling(ClassPath.classNameToTasty(file.getName))
            java.nio.file.Files.exists(tastyPath)

    def stripSourceExtension(fileName: String): String =
        if endsSourceExtension(fileName): stripExtension(fileName)
        else: raise new FatalError("Unexpected source file ending: " + fileName)

    def endsSourceExtension(fileName: String): Boolean =
        ends(fileName, FileExtension.Scala.withDot) or ends(fileName, FileExtension.Java.withDot)

    def dirPath(forPackage: String): String = forPackage.replace(".", JFile.separatorChar)

    inline private def ends(filename: String, suffix: String) =
        filename.endsWith(suffix) and filename.length > suffix.length

    def stripExtension(fileName: String): String = fileName.substring(0, fileName.lastIndexOf("."))

    # probably it should match a pattern like [a-z_]{1}[a-z0-9_]* but it cannot be changed
    # because then some tests in partest don't pass
    def mayBeValidPackage(dirName: String): Boolean =
        (dirName != "META-INF") and (dirName != "") and (dirName.charAt(0) != ".")
