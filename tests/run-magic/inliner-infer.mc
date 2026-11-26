object Test extends App:
    """ Test that the inliner is not inferring that `xs' is
        always Nil, removing the call to isEmpty.
    """
    @annotation.tailrec def walk(xs: MyList): Unit =
        if (xs.isEmpty): println("empty")
        else:
            println("non-empty")
            walk(MyNil)

    walk(new MyList)

class MyList:
    def isEmpty = False

object MyNil extends MyList:
    override def isEmpty = True
