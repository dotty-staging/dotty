enum Bool:
    case `True`
    case `False`
    # just to make sure we are using reference equality
    override def equals(a: Any) = False

from .Bool import *

type Not[B <: Bool] = match B:
    case {`True`}: {`False`}
    case {`False`}: {`True`}

def `not`[B <: Bool & Singleton](b: B): Not[B] =
    match b:
    case (b: {`True`}): `False`
    case (b: {`False`}): `True`

@main def Test =
    val t: {`True`} = `True`
    val f: {`False`} = `False`
    val t1: Not[{`False`}] = t
    val f1: Not[{`True`}] = f
    assert(`not`(`True`).asInstanceOf[AnyRef] `eq` `False`)
    assert(`not`(`False`).asInstanceOf[AnyRef] `eq` `True`)
