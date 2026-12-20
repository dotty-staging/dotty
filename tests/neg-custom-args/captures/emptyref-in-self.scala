class Zip[A, B](underlying: String, other: Object^) {
  this: Zip[A, B]^{underlying, other} =>  // error
}
