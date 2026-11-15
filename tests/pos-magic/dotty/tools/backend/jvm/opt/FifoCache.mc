#[
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
]#

# package dotty.tools
# package backend.jvm
# package opt
from java import util
from java.util.concurrent import ConcurrentHashMap, ConcurrentLinkedQueue
from java.util import LinkedHashMap, Map as JMap
from scala.collection import mutable
from scala.jdk.CollectionConverters import *

# TODO it seems the !threadsafe case (admittedly not much code) is dead?

object FifoCache:
    def apply[K, V](maxSize: Int, threadsafe: Boolean): mutable.Map[K, V] =
        require(maxSize > 0)
        if (threadsafe): new ConcFifoCache(maxSize) else: new FifoCache[K, V](maxSize).asScala

    private class FifoCache[K, V](maxSize: Int) extends util.LinkedHashMap[K, V]:
        override def removeEldestEntry(eldest: JMap.Entry[K, V]): Boolean = size() > maxSize

    private class ConcFifoCache[K, V](maxSize: Int) extends mutable.Map[K, V]:
        private val cache: ConcurrentHashMap[K, V] = new ConcurrentHashMap
        private val queue: ConcurrentLinkedQueue[K] = new ConcurrentLinkedQueue
        def get(key: K): Option[V] = Option(cache.get(key))

        def subtractOne(key: K): {self} =
            cache.remove(key)
            queue.remove(key)
            self

        def addOne(elem: (K, V)): {self} =
            while (cache.size() >= maxSize):
                val oldest = queue.poll()
                if (oldest != None): cache.remove(oldest)
            queue.add(elem._1)
            cache.put(elem._1, elem._2)
            self

        def iterator: Iterator[(K, V)] = cache.entrySet.iterator.asScala.map(e => (e.getKey, e.getValue))
