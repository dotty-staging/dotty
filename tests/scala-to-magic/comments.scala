// License header
// second line

package foo.bar

import scala.collection.mutable // for buffers

/* A block comment
 * spanning lines
 */
class C(x: Int /* the x */, y: Int) { // C's body
  // before f
  def f = x + 1 // trailing f

  /** Doc of g */
  def g(z: Int): Int = {
    // inside g
    val a = z * 2 // double
    a + 1
    // end of g's block
  }

  def h(n: Int) = n match {
    // first case
    case 0 => "zero" // zero
    // second case
    case _ => "other"
  }
  //[bracket] comment
  val v = 1 /* inline block */
  // end of C
} // after C

object O:
  def k =
    1 // one
  def m(
    a: Int, // the a
    b: Int  // the b
  ) = a + b
  def n = m(1 /* one */, 2)
  def t = { // a string
    """first
second"""
  }
  // trailing in O

// end of file
