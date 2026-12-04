# package dotty.tools.dotc.quoted
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.util import Property
from .dotty.tools.dotc.ast import tpd

object QuotesCache:
    from .tpd import *

    private val QuotesCacheKey = new Property.Key[collection.mutable.Map[String | List[String], Tree]]
    """ A key to be used in a context property that caches the unpickled trees"""

    def getTree(pickled: String | List[String])(using Context): Option[Tree] =
        """ Get the cached tree of the quote"""
        ctx.property(QuotesCacheKey).get.get(pickled)

    def update(pickled: String | List[String], tree: Tree)(using Context): Unit =
        """ Update the cached tree of the quote"""
        ctx.property(QuotesCacheKey).get.update(pickled, tree)

    def init(ctx: FreshContext): {ctx} =
        """ Context with a cache for quote trees and tasty bytes"""
        ctx.setProperty(QuotesCacheKey, collection.mutable.Map.empty)
