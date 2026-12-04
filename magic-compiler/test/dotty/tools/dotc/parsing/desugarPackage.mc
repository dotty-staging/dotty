# package dotty.tools
# package dotc
# package parsing
from .core import *
from .ast import *

object desugarPackage extends DeSugarTest:
    def test() =
        reset()
        start = System.nanoTime()
        startNodes = Trees.ntrees
        parseDir("./src")
        ms1 = (System.nanoTime() - start) / 1000000
        nodes = Trees.ntrees
        buf = parsedTrees `map` desugarTree
        ms2 = (System.nanoTime() - start) / 1000000
        println:
            s"{parsed} files parsed in {ms1}ms, {nodes - startNodes} nodes desugared in {ms2 - ms1}ms, total trees created = {Trees.ntrees - startNodes}"
        ctx.reporter.printSummary()

    def main(args: Array[String]): Unit =
        #    parse("/Users/odersky/workspace/scala/src/compiler/scala/tools/nsc/doc/model/ModelFactoryTypeSupport.scala")
        for i in 0 `until` 10: test()
