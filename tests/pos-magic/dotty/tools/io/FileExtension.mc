# package dotty.tools.io
enum FileExtension(val toLowerCase: String):
    case Tasty extends FileExtension("tasty")
    case Betasty extends FileExtension("betasty")
    case Class extends FileExtension("class")
    case Sig extends FileExtension("sig")
    case Jar extends FileExtension("jar")
    case Scala extends FileExtension("scala")
    case ScalaScript extends FileExtension("sc")
    case Java extends FileExtension("java")
    case Magic extends FileExtension("mc")
    case Zip extends FileExtension("zip")
    case Inc extends FileExtension("inc")
    case Empty extends FileExtension("")

    private case External(override toLowerCase: String) extends FileExtension(toLowerCase)
    """ Fallback extension"""

    # The comparisons below use `eq` rather than `==`: all the compared cases are
    # singletons without `equals` overrides, and the only equals-overriding case
    # `External` can never equal a singleton case, so `==` and `eq` agree while
    # `eq` avoids the virtual `equals` dispatch on this very hot path.

    def isEmpty: Boolean = self `eq` Empty
    """ represents an empty file extension."""

    val withDot: String = "." + toLowerCase
    """ the full extension including a leading dot"""

    override def toString: String = toLowerCase

    def isTasty = self `eq` Tasty
    """ represents `".tasty"`"""

    def isBetasty = self `eq` Betasty
    """ represents `".betasty"`"""

    def isClass = self `eq` Class
    """ represents `".class"`"""

    def isSig = self `eq` Sig
    """ represents `".sig"`, a class signature in the JDK's `ct.sym`"""

    def isScala = self `eq` Scala
    """ represents `".scala"`"""

    def isScalaScript = self `eq` ScalaScript
    """ represents `".sc"`"""

    def isJava = self `eq` Java
    """ represents `".java"`"""

    def isMagic = self `eq` Magic
    """ represents `".mc"`"""

    def isJar: Boolean = self `eq` Jar
    """ represents `".jar"`"""

    def isZip: Boolean = self `eq` Zip
    """ represents `".zip"`"""

    def isJarOrZip: Boolean = isJar or isZip
    """ represents `".jar"` or `".zip"`"""

    def isSourceExtension: Boolean = isScala or isJava
    """ represents `".scala"` or `".java"`"""

    def isScalaBinary: Boolean = isClass or isTasty
    """ represents `".class"` or `".tasty"`"""

object FileExtension:
    # this will be optimised to a single hashcode + equality check, and then fallback to slowLookup,
    # keep in sync with slowLookup.
    private def initialLookup(s: String): FileExtension =
        match s:
        case "tasty": Tasty
        case "class": Class
        case "sig": Sig
        case "jar": Jar
        case "scala": Scala
        case "sc": ScalaScript
        case "java": Java
        case "mc": Magic
        case "zip": Zip
        case "inc": Inc
        case "betasty": Betasty
        case _: slowLookup(s)

    # slower than initialLookup, keep in sync with initialLookup
    private def slowLookup(s: String): FileExtension =
        if s.equalsIgnoreCase("tasty"): Tasty
        else if s.equalsIgnoreCase("class"): Class
        else if s.equalsIgnoreCase("sig"): Sig
        else if s.equalsIgnoreCase("jar"): Jar
        else if s.equalsIgnoreCase("scala"): Scala
        else if s.equalsIgnoreCase("sc"): ScalaScript
        else if s.equalsIgnoreCase("java"): Java
        else if s.equalsIgnoreCase("zip"): Zip
        else if s.equalsIgnoreCase("inc"): Inc
        else if s.equalsIgnoreCase("betasty"): Betasty
        else: External(s)

    def `from`(s: String): FileExtension = if s.isEmpty: Empty else: initialLookup(s)
