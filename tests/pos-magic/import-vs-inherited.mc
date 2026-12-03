# The members of a class and the imports in its body are in the same scope. So a
# reference to a name that is both inherited and imported in the class body is
# ambiguous. In Scala, the inherited member is chosen. Minimized from the Magic
# translations of TypeComparer.scala (group A) and WeakHashSet.scala (group B).

# A: an import of the companion's members, one of which has the name of an inherited member
trait Handling:
    def isSub(x: Int): Boolean = x > 0

class Comparer extends Handling:
    from .Comparer import *
    def test1 = isSub(1)         # ok, inherited beats wildcard import
    def test2 = self.isSub(1)    # ok

object Comparer:
    def isSub(x: Int): Boolean = x >= 0

# B: an import of an object's members includes the universal members of the object,
# such as `getClass`, which the class inherits as well
class Holder:
    from .Holder import *
    def name1 = getClass.getSimpleName         # ok, inherited beats wildcard import
    def name2 = self.getClass.getSimpleName    # ok
    def size = defaultSize                     # ok

object Holder:
    val defaultSize = 8
