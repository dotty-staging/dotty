# package dotty
# package tools
# package vulpix
from .dotc.reporting import TestReporter
from java.util.concurrent import ConcurrentLinkedDeque
case class FailedTestInfo(title: String, extra: String)
