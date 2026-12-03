# A file with definitions not named like it is wrapped in an object, whose body
# contains the imports. These then shadow the members of the package.

from java.nio.file import Path

def toPathWrapped(s: String): Path = java.nio.file.Paths.get(s)    # ok
