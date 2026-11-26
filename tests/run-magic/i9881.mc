# scalajs: --skip

from java.io import *
class Config(s: String)
class ConfigException(@transient val config: Config = None) extends java.io.Serializable

object Test:
    def main(args: Array[String]): Unit =
        e = new ConfigException(new Config("not serializable"))
        byteStream = new ByteArrayOutputStream
        objectStream = new ObjectOutputStream(byteStream)
        objectStream.writeObject(e)
        objectStream.close()
        bytes = byteStream.toByteArray()
        inStream = new ByteArrayInputStream(bytes)
        inObjectStream = new ObjectInputStream(inStream)
        copy = inObjectStream.readObject()
        inObjectStream.close()
