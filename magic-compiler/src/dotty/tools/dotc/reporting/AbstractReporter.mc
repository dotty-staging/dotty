# package dotty.tools
# package dotc
# package reporting
abstract class AbstractReporter extends Reporter, UniqueMessagePositions, HideNonSensicalMessages, MessageRendering
"""This class mixes in a few standard traits, so that it is easier to extend from Java."""
