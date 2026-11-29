object Test:
    def main(args: Array[String]): Unit =
        c1 = (new C1).getClass
        c2 = (new C2).getClass
        c3 = (new C3).getClass
        c4 = (new C4).getClass
        println("C1 super class: " + c1.getSuperclass)
        println("C1 interfaces: " + c1.getInterfaces.toList)
        println("C2 super class: " + c2.getSuperclass)
        println("C2 interfaces: " + c2.getInterfaces.toList)
        println("C3 super class: " + c3.getSuperclass)
        println("C3 interfaces: " + c3.getInterfaces.toList)
        println("C4 super class: " + c4.getSuperclass)
        println("C4 interfaces: " + c4.getInterfaces.toList)
