sealed trait ISimpleValue
sealed trait IListValue extends ISimpleValue
sealed trait IAtomicValue[O] extends ISimpleValue
sealed trait IAbstractDoubleValue[O] extends IAtomicValue[O]
sealed trait IDoubleValue extends IAbstractDoubleValue[Double]
case class ListValue(items: List[IAtomicValue[?]]) extends IListValue
class DoubleValue(val data: Double) extends IDoubleValue

object Test extends App:
    # match is exhaustive
    match ((new DoubleValue(1)): ISimpleValue):
    case (m: IListValue): println("list")
    case (a: IAtomicValue[_]): println("atomic")
