# package dotty.tools.tasty.besteffort
from java.util import UUID
from .BestEffortTastyFormat import MajorVersion, MinorVersion, ExperimentalVersion, bestEffortHeader, header
from .dotty.tools.tasty import UnpicklerConfig, TastyHeaderUnpickler, TastyReader, UnpickleException, TastyFormat, TastyVersion

sealed abstract case class BestEffortTastyHeader(uuid: UUID, majorVersion: Int, minorVersion: Int, patchVersion: Option[Int], experimentalVersion: Int, toolingVersion: String)
"""The Best Effort Tasty Header consists of six fields:
   - uuid
     - contains a hash of the sections of the Best Effort TASTy file
   - majorVersion
     - matching the TASTy format version that last broke backwards compatibility
   - minorVersion
     - matching the TASTy format version that last broke forward compatibility
   - patchVersion
     - specyfing the best effort TASTy version. Currently unused, kept as a reserved space.
       Empty if it was serialized as a regular TASTy file with reagular tasty header.
   - experimentalVersion
     - 0 for final compiler version
     - positive for between minor versions and forward compatibility
       is broken since the previous stable version.
   - toolingVersion
     - arbitrary string representing the tooling that produced the Best Effort TASTy
"""
