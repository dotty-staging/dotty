object Test extends App:
    object Color extends Enumeration:
        val Red = Value
        val Green = Value
        val Blue = Value

    class MyColor extends Enumeration:
        val Red = Value
        val Green = Value
        val Blue = Value

    println(Color.Red)
    println(Color.Green)
    println(Color.Blue)
    val col = new MyColor
    println(col.Blue)
    println(col.Green)
    println(col.Red)
