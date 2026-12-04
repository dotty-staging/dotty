#[
 * Copyright (c) 2014 Contributor. All rights reserved.
]#
# package dotty.tools.dotc.classpath
import java.io.File as JFile
from java.net import URI
from java.nio.file import FileSystems, Files
from .dotty.tools.dotc.classpath.PackageNameUtils import packageContains, separatePkgAndClassNames
from .dotty.tools.io import AbstractFile, PlainFile
from .FileUtils import *
from .PlainFile import toPlainFile
from scala.jdk.CollectionConverters import *
from scala.collection import mutable

private class DirectoryClassPath(#[protected]# override val dir: JFile) extends JFileDirectoryLookup[BinaryFileEntry]:
    override def findClassFile(className: String): Option[AbstractFile] =
        relativePath = FileUtils.dirPath(className)
        classFile = new JFile(dir, relativePath + ".class")
        if classFile.exists: Some(classFile.toPath.toPlainFile) else: `None`

    #[protected]# def createFileEntry(file: AbstractFile): BinaryFileEntry = BinaryFileEntry(file)

    #[protected]# def isMatchingFile(f: JFile): Boolean =
        f.isTasty or f.isBestEffortTasty or (f.isClass and not f.hasSiblingTasty)

    override def classes(inPackage: String): Iterable[BinaryFileEntry] = files(inPackage)
