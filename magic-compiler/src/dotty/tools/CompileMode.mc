# package dotty.tools
from scala.annotation import tailrec
from scala.io import Source
from scala.util import Using, Success, Failure
from java.io import File

enum CompileMode:
    case Guess
    case Compile
    case Decompile
    case PrintTasty
    case Script
