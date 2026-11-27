#> using options -language:experimental.erasedDefinitions

trait DBMeta[A] extends compiletime.Erased
trait Table[A]
case class Saved[A]()

object Saved:
    def table[A](using dbm: DBMeta[A]): Table[Saved[A]] =
        new Table[Saved[A]]:
            pass

case class deleteBulk[A](`as`: List[Saved[A]])(using dbm: DBMeta[A], tbl: Table[A]):
    witness val savedTable: Table[Saved[A]] = Saved.table[A]

case class Foo()

object Foo:
    witness val dbMeta: DBMeta[Foo] =
        new DBMeta[Foo]:
            pass

    witness val table: Table[Foo] =
        new Table[Foo]:
            pass

@main def Test =
    del = deleteBulk(List(Saved[Foo]()))
    del.savedTable
