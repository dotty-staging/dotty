// Protected members can be accessed through a stable alias of `this`,
// such as `private val outer: this.type = this`, as they can through `this`.
package p:
  abstract class VT:
    protected def stopAt: Int = 1

package q:
  abstract class TM extends p.VT:
    private val outer: this.type = this
    def apply(x: Int): Int
    def andThen(f: Int => Int): TM = new TM:
      override def stopAt = outer.stopAt + 1
      def apply(x: Int) = f(outer(x))
    def stop = stopAt

@main def Test =
  val tm = new q.TM:
    def apply(x: Int) = x + 1
  val tm2 = tm.andThen(_ * 2)
  assert(tm2(3) == 8)
  assert(tm2.stop == 2)
