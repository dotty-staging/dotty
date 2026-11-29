from java.io import *
from java.net import URLClassLoader

object Test:
    def main(args: Array[String]): Unit = test()

    def test(): Unit =
        loader = getClass.getClassLoader.asInstanceOf[URLClassLoader]
        loaderCClass = classOf[C]

        def deserializedInThrowawayClassloader =
            val throwawayLoader: java.net.URLClassLoader =
                new java.net.URLClassLoader(loader.getURLs, ClassLoader.getSystemClassLoader):
                    val maxMemory = Runtime.getRuntime.maxMemory()
                    val junk = new Array[Long]((maxMemory / 8 / 4).toInt)

            clazz = throwawayLoader.loadClass("C")
            assert(clazz != loaderCClass)
            clazz.newInstance()

        # This would OOM by the fifth iteration if we leaked `throwawayLoader` during
        # deserialization.
        (1 `to` 5) `foreach` (i => deserializedInThrowawayClassloader)
