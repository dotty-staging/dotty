type T = {_: Int with:
  type U <: Object
  val x: Int
}
type U = {_: Int with type U <: Object; val x: Int }
