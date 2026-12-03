# package dotty.tools
# package dotc.config
from scala.annotation.internal import sharable
from scala.util import Try, Success, Failure

abstract class ScalaBuild extends Ordered[ScalaBuild]:
    """Represents the data after the dash in major.minor.rev-build"""
    def unparse: String
    """Return a version of this build information that can be parsed back into the
       same ScalaBuild
    """

object ScalaBuild:
    case class Development(id: String) extends ScalaBuild:
        """ A development, test, nightly, snapshot or other "unofficial" build"""
        def unparse: String = s"-{id}"

        def compare(that: ScalaBuild): Int =
            match that:
            # sorting two development builds based on id is reasonably valid for two versions created with the same schema
            # otherwise it's not correct, but since it's impossible to put a total ordering on development build versions
            # this is a pragmatic compromise
            case Development(thatId): id `compare` thatId
            # assume a development build is newer than anything else, that's not really true, but good luck
            # mapping development build versions to other build types
            case _: 1

    case object Final extends ScalaBuild:
        """ A final build"""
        def unparse: String = ""

        def compare(that: ScalaBuild): Int =
            match that:
            case Final: 0
            # a final is newer than anything other than a development build or another final
            case Development(_): -1
            case _: 1

    case class RC(n: Int) extends ScalaBuild:
        """ A candidate for final release"""
        def unparse: String = s"-RC{n}"

        def compare(that: ScalaBuild): Int =
            match that:
            # compare two rcs based on their RC numbers
            case RC(thatN): n - thatN
            # an rc is older than anything other than a milestone or another rc
            case Milestone(_): 1
            case _: -1

    case class Milestone(n: Int) extends ScalaBuild:
        """ An intermediate release"""
        def unparse: String = s"-M{n}"

        def compare(that: ScalaBuild): Int =
            match that:
            # compare two milestones based on their milestone numbers
            case Milestone(thatN): n - thatN
            # a milestone is older than anything other than another milestone
            case _: -1
