import scala.quoted.*

object CapMacro:
  inline def inspectTree(inline x: Any): String = ${ inspectTreeImpl('x) }

  private def inspectTreeImpl(x: Expr[Any])(using Quotes): Expr[String] =
    import quotes.reflect.*
    var seenAnnotatedTrees = 0
    var seenAnnotatedTypes = 0
    val acc = new TreeAccumulator[Int]:
      def foldTree(acc: Int, tree: Tree)(owner: Symbol): Int =
        tree match
          case Annotated(_, _) => seenAnnotatedTrees += 1
          case _ => ()
        tree match
          case t: TypeTree =>
            t.tpe match
              case AnnotatedType(u, ann) =>
                seenAnnotatedTypes += 1
                val rt = AnnotatedType(u, ann)
                assert(rt =:= t.tpe, s"Round-trip mismatch: $rt vs ${t.tpe}")
              case _ => ()
          case _ => ()
        foldOverTree(acc + 1, tree)(owner)
    val count = acc.foldTree(0, x.asTerm)(Symbol.spliceOwner)
    assert(seenAnnotatedTrees >= 3, s"Expected >= 3 capturing type trees, got $seenAnnotatedTrees")
    assert(seenAnnotatedTypes >= 3, s"Expected >= 3 capturing types, got $seenAnnotatedTypes")

    val mapped = (new TreeMap {}).transformTerm(x.asTerm)(Symbol.spliceOwner)
    val shown = mapped.show
    assert(!shown.contains("{c.type}"), s"Invalid capture syntax in SourceCode: $shown")
    val struct = mapped.show(using Printer.TreeStructure)
    assert(struct.contains("CapturingTypeTree"), s"Expected CapturingTypeTree in TreeStructure: $struct")
    Expr(s"count=$count annTrees=$seenAnnotatedTrees annTypes=$seenAnnotatedTypes")
