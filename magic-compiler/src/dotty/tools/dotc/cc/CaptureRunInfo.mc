# package dotty.tools.dotc
# package cc
from .core.Contexts import Context, ctx
from .config.Printers import capt

trait CaptureRunInfo:
    val self: Run
    private val _self_ : {self} = self
    private var maxSize := 0
    private var maxPath: List[CaptureSet.DerivedVar] := Nil

    open def recordPath(size: Int, path: => List[CaptureSet.DerivedVar]): Unit =
        if size > maxSize:
            maxSize := size
            maxPath := path

    open def printMaxPath()(using Context): Unit =
        if maxSize > 0:
            println(s"max derived capture set path length: {maxSize}")
            println(s"max derived capture set path: {maxPath.map(_.summarize).reverse}")

    #[protected]# open def reset(): Unit =
        maxSize := 0
        maxPath := Nil
end CaptureRunInfo
