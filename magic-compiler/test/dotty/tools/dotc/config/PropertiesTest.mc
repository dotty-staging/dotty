# package dotty.tools.dotc.config
from .org.junit import Before
from .org.junit import Test
from .org.junit.Assert import *

class PropertiesTest:
    inline val TestProperty = "dotty.tools.dotc.config.PropertiesTest.*_test_property__"
    @Before def beforeEach(): Unit = Properties.clearProp(TestProperty)

    @Test def testPropOrNone(): Unit =
        assertEquals(Properties.propOrNone(TestProperty), `None`)
        Properties.setProp(TestProperty, "foo")
        assertEquals(Properties.propOrNone(TestProperty), Some("foo"))

    @Test def testPropOrElse(): Unit =
        assertEquals(Properties.propOrElse(TestProperty, "bar"), "bar")
        Properties.setProp(TestProperty, "foo")
        var done := False
        assertEquals(
            Properties.propOrElse(TestProperty, local:
                done := True
                "bar"
            ),
            "foo"
        )
        assertFalse("Does not evaluate alt if not needed", done)

    @Test def testEnvOrElse(): Unit =
        assertEquals(Properties.envOrElse("_PropertiesTest_NOT_DEFINED", "test"), "test")
        var done := False
        envName = System.getenv().keySet().iterator().next()
        assertNotEquals(
            Properties.envOrElse(envName, local:
                done := True
                "bar"
            ),
            "bar"
        )
        assertFalse("Does not evaluate alt if not needed", done)
