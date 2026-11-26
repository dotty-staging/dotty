from .sys import *

object Test:
    """ Basic sys.Prop test."""
    val key = "ding.dong.doobie"

    def bool() =
        prop = BooleanProp.valueIsTrue(key)
        assert(prop.key == key)
        prop.clear()
        assert(not prop.value)
        assert(not prop.isSet)
        assert(prop.get != None)
        prop `set` "dingus"
        assert(prop.get == "dingus")
        assert(not prop.value)
        prop `set` "true"
        assert(prop.value)
        prop.toggle()
        assert(not prop.value)
        prop.enable()
        assert(prop.value)
        prop.disable()
        assert(not prop.value)

    def int() =
        prop = Prop[Int](key)
        prop.clear()
        assert(prop.value == 0)
        prop.set("523")
        assert(prop.value == 523)
        prop.set("DingusInt")
        try:
            println(prop.value)
            assert(False, "should not get here")
        except Exception: ()

    def double() =
        prop = Prop[Double](key)
        prop.set("55.0")
        assert(prop.value == 55.0)

    def main(args: Array[String]): Unit =
        bool()
        int()
        double()
