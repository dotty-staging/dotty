#[ @author  James Iry
]#
# package dotty.tools
# package dotc.config
from scala.annotation.internal import sharable
from scala.util import Try, Success, Failure

sealed abstract class ScalaVersion extends Ordered[ScalaVersion]:
    """Represents a single Scala version in a manner that
       supports easy comparison and sorting.
    """
    def unparse: String

# this could be done more cleanly by importing scala.math.Ordering.Implicits, but we have to do these
# comparisons a lot so I'm using brute force direct style code

@sharable object ScalaVersion:
    """Methods for parsing ScalaVersions"""
    @sharable case object NoScalaVersion extends ScalaVersion:
        """A scala version that sorts higher than all actual versions"""
        def unparse: String = "none"

        def compare(that: ScalaVersion): Int =
            match that:
            case NoScalaVersion: 0
            case _: 1

    case class SpecificScalaVersion(major: Int, minor: Int, rev: Int, build: ScalaBuild) extends ScalaVersion:
        """A specific Scala version, not one of the magic min/max versions. An SpecificScalaVersion
           may or may not be a released version - i.e. this same class is used to represent
           final, release candidate, milestone, and development builds. The build argument is used
           to segregate builds
        """
        def unparse: String = s"{major}.{minor}.{rev}.{build.unparse}"

        def compare(that: ScalaVersion): Int =
            match that:
            case SpecificScalaVersion(thatMajor, thatMinor, thatRev, thatBuild):
                if (major < thatMajor): -1
                else if (major > thatMajor): 1
                else if (minor < thatMinor): -1
                else if (minor > thatMinor): 1
                else if (rev < thatRev): -1
                else if (rev > thatRev): 1
                else: build `compare` thatBuild
            case AnyScalaVersion: 1
            case NoScalaVersion: -1

    @sharable case object AnyScalaVersion extends ScalaVersion:
        """A Scala version that sorts lower than all actual versions"""
        def unparse: String = "any"

        def compare(that: ScalaVersion): Int =
            match that:
            case AnyScalaVersion: 0
            case _: -1

    private val dot = "\\."
    private val dash = "\\-"
    private def `not`(s: String) = s"[^{s}]"
    private val R = s"(({`not`(dot)}*)({dot}({`not`(dot)}*)({dot}({`not`(dash)}*)({dash}(.*))?)?)?)".r

    def parse(versionString: String): Try[ScalaVersion] =
        def failure =
            Failure:
                new NumberFormatException(s"There was a problem parsing {versionString}. " + "Versions should be in the form major[.minor[.revision]] " + "where each part is a positive number, as in 2.10.1. " + "The minor and revision parts are optional.")

        def toInt(s: String | Null) =
            match s:
            case None | "": 0
            case _: s.nn.toInt

        def isInt(s: String) = Try(toInt(s)).isSuccess
        from .ScalaBuild import *

        def toBuild(s: String | Null) =
            match s:
            case None | "FINAL": Final
            case s if (s.toUpperCase.startsWith("RC") and isInt(s.substring(2))): RC(toInt(s.substring(2)))
            case s if (s.toUpperCase.startsWith("M") and isInt(s.substring(1))):
                Milestone(toInt(s.substring(1)))
            case _: Development(s.nn)

        try:
            match versionString:
            case "" | "any": Success(AnyScalaVersion)
            case "none": Success(NoScalaVersion)
            case R(_, majorS, _, minorS, _, revS, _, buildS):
                Success(SpecificScalaVersion(toInt(majorS), toInt(minorS), toInt(revS), toBuild(buildS)))
            case _: failure
        except NumberFormatException as e: failure

    val current: ScalaVersion = parse(scala.util.Properties.versionNumberString).get
    """The version of the compiler running now"""
