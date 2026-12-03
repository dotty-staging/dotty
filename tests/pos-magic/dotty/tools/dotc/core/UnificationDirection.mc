# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .printing import Showable
from .util import SimpleIdentitySet, SimpleIdentityMap

enum UnificationDirection:
    """ When calling `Constraint#addLess(p1, p2, ...)`, the caller might end up
        unifying one parameter with the other, this enum lets `addLess` know which
        direction the unification will take.
    """
    case NoUnification
    """ Neither p1 nor p2 will be instantiated."""

    case KeepParam1
    """ `p2 := p1`, p1 left uninstantiated."""

    case KeepParam2
    """ `p1 := p2`, p2 left uninstantiated."""
