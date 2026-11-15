# package dotty.tools.dotc.staging
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.staging.StagingLevel import *
from dotty.tools.dotc.util import Property
from scala.collection.mutable import LinkedHashSet

object QuoteTypeTags:
    private val TaggedTypes = new Property.Key[LinkedHashSet[TermRef]]

    def inContextWithQuoteTypeTags(body: Context ?=> tpd.Tree)(using Context): (List[tpd.Tree], tpd.Tree) =
        val tags = LinkedHashSet.empty[TermRef]
        val transformed = body(using ctx.fresh.setProperty(TaggedTypes, tags))
        (tags.toList.map(tpd.ref(_)), transformed)

    def getTagRef(spliced: TermRef)(using Context): Type =
        ctx.property(TaggedTypes).get += spliced
        spliced.select(tpnme.Underlying)
