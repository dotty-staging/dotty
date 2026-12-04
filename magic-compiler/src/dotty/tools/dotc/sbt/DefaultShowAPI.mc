# package dotty.tools.dotc
# package sbt
from .xsbti.api import *
from scala.util import Try

object DefaultShowAPI:
    private lazy val defaultNesting =
        Try(java.lang.Integer.parseInt(sys.props.get("sbt.inc.apidiff.depth").get)) `getOrElse` 2

    def apply(d: Definition): String = ShowAPI.showDefinition(d)(using defaultNesting)
    def apply(d: Type): String = ShowAPI.showType(d)(using defaultNesting)
    def apply(a: ClassLike): String = ShowAPI.showApi(a)(using defaultNesting)
