import language.experimental.modularity

trait Base:
  type X

type CapRefined = (Base { type X = Int })^

class Sub extends CapRefined
