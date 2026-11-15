type T = (_: A).B  # ok

type Bad = (_ <: String: A).B # error # error # error
