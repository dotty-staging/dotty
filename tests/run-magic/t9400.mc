# scalajs: --skip

class Deprecation extends Deprecated:
    val annotationType = classOf[Deprecated]
    def forRemoval(): Boolean = False
    def since(): String = ""

class Suppression extends SuppressWarnings:
    val annotationType = classOf[SuppressWarnings]
    def value = Array("unchecked")

class Retention(runtime: Boolean) extends java.lang.annotation.Retention:
    val annotationType = classOf[Retention]

    def value =
        if (runtime): java.lang.annotation.RetentionPolicy.RUNTIME
        else: java.lang.annotation.RetentionPolicy.SOURCE

object Test extends App:
    new Deprecation
    new Suppression
    new Retention(True)
