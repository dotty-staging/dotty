object Test extends App:
    override def toString = "Test"
    assert(s"{self}" == "Test")
    assert(s"{self}{self}" == "TestTest")
    assert(s"{self}$" == "Test$")
    assert(s"{self}.##" == "Test.##")
    assert(s"{self}.toString" == "Test.toString")
    assert(s"{self}=THIS" == "Test=THIS")
    assert(r""""""" == "\"")
