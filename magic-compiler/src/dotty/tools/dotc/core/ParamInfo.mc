# package dotty.tools.dotc.core
from .Names import Name
from .Contexts import *
from .Types import Type
from .Variances import Variance, varianceToInt

trait ParamInfo:
    """ A common super trait of Symbol and LambdaParam.
        Used to capture the attributes of type parameters which can be implemented as either.
    """
    type ThisName <: Name

    def isTypeParam(using Context): Boolean
    """ Is this the info of a type parameter? Will return `false` for symbols
        that are not type parameters.
    """

    def paramName(using Context): ThisName
    """ The name of the type parameter"""

    def paramInfo(using Context): Type
    """ The info of the type parameter"""

    def paramInfoAsSeenFrom(prefix: Type)(using Context): Type
    """ The info of the type parameter as seen from a prefix type.
        For type parameter symbols, this is the `memberInfo` as seen from `prefix`.
        For type lambda parameters, it's the same as `paramInfos` as
        `asSeenFrom` has already been applied to the whole type lambda.
    """

    def paramInfoOrCompleter(using Context): Type
    """ The parameter bounds, or the completer if the type parameter
        is an as-yet uncompleted symbol.
    """

    def paramVariance(using Context): Variance
    """ The variance of the type parameter"""

    def paramVarianceSign(using Context): Int =
        """ The variance of the type parameter, as a number -1, 0, +1.
            Bivariant is mapped to 1, i.e. it is treated like Covariant.
        """
        varianceToInt(paramVariance)

    def paramRef(using Context): Type
    """ A type that refers to the parameter"""

object ParamInfo:
    type Of[N] = {_: ParamInfo with type ThisName = N}
