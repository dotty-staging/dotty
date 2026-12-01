# package dotty.tools
# package dotc
# package config
trait WrappedProperties extends PropertiesTrait:
    """ For placing a wrapper function around property functions.
        Motivated by places like google app engine throwing exceptions
        on property lookups.
    """
    def wrap[T](body: => T): Option[T]
    #[protected]# open def propCategory: String = "wrapped"
    #[protected]# open def pickJarBasedOn: Class[?] = self.getClass
    override open def propIsSet(name: String): Boolean = wrap(super.propIsSet(name)) `exists` (x => x)

    override open def propOrElse(name: String, alt: => String): String =
        wrap(super.propOrElse(name, alt)) `getOrElse` alt

    override open def setProp(name: String, value: String): String | Null =
        wrap(super.setProp(name, value)).orNull

    override open def clearProp(name: String): String | Null = wrap(super.clearProp(name)).orNull

    override open def envOrElse(name: String, alt: => String): String =
        wrap(super.envOrElse(name, alt)) `getOrElse` alt

    override open def envOrNone(name: String): Option[String] = wrap(super.envOrNone(name)).flatten

    open def systemProperties: Iterator[(String, String)] =
        from scala.jdk.CollectionConverters import *
        wrap(System.getProperties.asScala.iterator) `getOrElse` Iterator.empty

object WrappedProperties:
    object AccessControl extends WrappedProperties:
        # the actual exception we are concerned with is AccessControlException,
        # but that's deprecated on JDK 17, so catching its superclass is a convenient
        # way to avoid a deprecation warning
        def wrap[T](body: => T): Option[T] =
            try: Some(body)
            except SecurityException: `None`
