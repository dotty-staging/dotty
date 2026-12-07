#[ The modifiers that each kind of definition does accept. The companion test
 * `tests/neg-magic/applicable-modifiers.mc` has the ones it rejects.
]#

from .caps import Stateful

trait Value:
    val overridden: Int = 0
    def method: Int = 0
    type Overridden = Int

witness val witnessValue: Int = 0
erased val erasedValue: Int = 0
lazy val lazyValue: Int = 0
inline val inlineValue: Int = 0

class Values extends Value:
    private val privateValue = 0
    protected val protectedValue = 0
    override val overridden: Int = 1
    open val openValue: Int = 0
    consume val consumedValue: Int = 0
    var mutableValue: Int := 0

class Methods extends Value, Stateful:
    private def privateMethod = 0
    protected def protectedMethod = 0
    override def method: Int = 1
    open def openMethod: Int = 0
    inline def inlineMethod: Int = 0
    transparent inline def transparentMethod: Int = 0
    consume def consumedMethod: Int = 0
    update def updatedMethod: Int = 0
    witness def witnessMethod: Int = 0

sealed abstract class Classes:
    private class PrivateClass
    protected class ProtectedClass
    open class OpenClass
    case class CaseClass(x: Int)

class Types extends Value:
    private type PrivateType = Int
    protected type ProtectedType = Int
    opaque type OpaqueType = Int
    override type Overridden = Int

class Objects:
    private object PrivateObject
    protected object ProtectedObject
    witness object WitnessObject
    case object CaseObject
