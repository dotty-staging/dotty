
trait TypeMap:
    def apply(tp: Int): Int
class TreeTypeMap(typeMap: TypeMap, treeMap: PartialFunction[String, String]):
    def apply(t: String) = treeMap(t)

def g(f: PartialFunction[Int, Int], xs: *Int) = f(1)

def h =
    g(local:
        case 1: 2
        case x: x
    , 1, 2)

def k(t: String) =
    new TreeTypeMap(
        typeMap = new TypeMap:
            def apply(tp: Int): Int = tp
        , treeMap = local:
            case "a": "b"
            case tree: tree
    )(t)
