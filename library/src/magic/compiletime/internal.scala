package magic.compiletime

object internal:
    transparent inline def not(x: Boolean): Boolean = !x

    transparent inline def and(inline x: Boolean, inline y: Boolean): Boolean = x && y
    transparent inline def or(inline x: Boolean, inline y: Boolean): Boolean = x || y

    transparent inline def is(inline x: Any, inline y: Any): Boolean =
        x.asInstanceOf[AnyRef] eq y.asInstanceOf[AnyRef]
