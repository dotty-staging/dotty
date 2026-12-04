abstract class VT:
  protected def stopAt: Int = 1

abstract class TM extends VT:
  private val outer: TM = this // not a this-type, so no protected access through it from a nested class
  def andThen: TM = new TM:
    override def stopAt = outer.stopAt // error
