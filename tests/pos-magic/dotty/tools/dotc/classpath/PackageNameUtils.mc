#[
 * Copyright (c) 2014 Contributor. All rights reserved.
]#
# package dotty.tools.dotc.classpath
private object PackageNameUtils:
    """Common methods related to package names represented as String"""
    def separateClassName(fullClassName: String): String =
        """ Like the full version below, when you only need the class name."""
        val lastDotIndex = fullClassName.lastIndexOf(".")
        if lastDotIndex == -1: fullClassName else: fullClassName.substring(lastDotIndex + 1)

    def separatePackageName(fullClassName: String): String =
        """ Like the full version below, when you only need the package name."""
        val lastDotIndex = fullClassName.lastIndexOf(".")
        if lastDotIndex == -1: ClassPath.RootPackage else: fullClassName.substring(0, lastDotIndex)

    inline def separatePkgAndClassNames(fullClassName: String): (String, String) =
        """@param fullClassName full class name with package
           @return (package, simple class name)
        """
        val lastDotIndex = fullClassName.lastIndexOf(".")
        if (lastDotIndex == -1): (ClassPath.RootPackage, fullClassName)
        else: (fullClassName.substring(0, lastDotIndex), fullClassName.substring(lastDotIndex + 1))

    def packagePrefix(inPackage: String): String =
        if (inPackage == ClassPath.RootPackage): "" else: inPackage + "."

    def packageContains(inPackage: String, packageDottedName: String) =
        """`true` if `packageDottedName` is a package directly nested in `inPackage`, for example:
             - `packageContains("scala", "scala.collection")`
             - `packageContains("", "scala")`
        """
        if (packageDottedName.contains(".")):
            packageDottedName.startsWith(inPackage) and packageDottedName.lastIndexOf(".") == inPackage.length
        else: inPackage == ""

    def dirPathTrailingSlash(pkg: String): String = FileUtils.dirPath(pkg) + java.io.File.separator

    def entryName(pkg: String, entry: String): String =
        if (pkg == ClassPath.RootPackage): entry
        else:
            val builder = new java.lang.StringBuilder(pkg.length + 1 + entry.length)
            builder.append(pkg)
            builder.append(".")
            builder.append(entry)
            builder.toString
