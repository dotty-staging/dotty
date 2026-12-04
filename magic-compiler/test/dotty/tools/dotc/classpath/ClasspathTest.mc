# package dotty.tools.dotc.classpath
from .dotty.tools.dotc.classpath import ClassPath
from .org.junit import Test
from java.io import File
from java.nio.file import Files, Paths

class ClasspathTest:
    def pathsep: String = sys.props("path.separator").nn
    def isWindows: Boolean = scala.util.Properties.isWin

    #
    # Cope with wildcard classpath entries, exercised with -classpath <cp>
    #
    # Verify that Windows users not forced to use backslash in classpath.
    #
    @Test def testWildcards(): Unit =
        outDir = Files.createTempDirectory("classpath-test")
        try:
            compilerLib = s"{if isWindows: "dist-win-x86_64" else: "dist"}/target/pack/lib"
            libdir = Paths.get(compilerLib).toFile
            if libdir.exists:
                libjarFiles = libdir.listFiles.toList.take(5)
                try:
                    for src in libjarFiles:
                        dest = Paths.get(s"{outDir}/{src.getName}")
                        printf("copy: %s\n", Files.copy(src.toPath, dest))
                    cp = Seq(s"{outDir}/*", "not-a-real-directory/*").mkString(pathsep).replace(c'\\', c'/')
                    libjars = libjarFiles.map(_.getName).toSet
                    # expand wildcard classpath entries, ignoring invalid entries
                    entries = ClassPath.expandPath(cp).map(Paths.get(_).toFile.getName)
                    # require one-to-one matches
                    assert(libjars == entries.toSet)
                    printf("%d entries\n", entries.size)
                    printf("%d libjars\n", libjars.size)
                    for entry in libjars: printf("libdir[%s]\n", entry)
                    for entry in entries: printf("expand[%s]\n", entry)
                    # verify that expanded classpath has expected jar names
                    for jar in libjars: assert(entries.contains(jar))
                except NullPointerException: ()
                # no test if unable to copy jars to outDir
        finally: deleteFile(outDir.toFile)

    private def deleteFile(target: File): Unit =
        if target.isDirectory: for member in target.listFiles.toList: deleteFile(member)
        target.delete()
    end deleteFile
