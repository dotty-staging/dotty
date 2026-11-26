from scala.reflect import TypeTest

type Matcher[A] = match A:
    case String: String

def patternMatch[A](a: Any)(using tt: TypeTest[Any, Matcher[A]]): Option[Matcher[A]] =
    # type T = RDF.Triple[Rdf]
    match a:
    case (res: Matcher[A]): Some(res)
    case _: `None`

def patternMatchWithAlias[A](a: Any)(using tt: TypeTest[Any, Matcher[A]]): Option[Matcher[A]] =
    type T = Matcher[A]
    match a:
    case (res: T): Some(res)
    case _: `None`

@main def Test =
    println(patternMatch[String]("abc"))
    println(patternMatchWithAlias[String]("abc"))
    println(patternMatch[String](1))
    println(patternMatchWithAlias[String](1))
