#[ `new` without a class type takes the class from the expected type, which
 * must be a class that can be instantiated.
]#

trait T
abstract class A

object Test:
    val t: T = new  # error
    val a: A = new  # error
