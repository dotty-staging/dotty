from java.nio.file import *

object WithImport:
    def describe(p: Path): String = p.toString                 # error, ambiguous
    def qualified(s: String): java.nio.file.Path = java.nio.file.Paths.get(s)  # ok
