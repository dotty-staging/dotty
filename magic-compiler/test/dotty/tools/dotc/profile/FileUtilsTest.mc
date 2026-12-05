# package dotty.tools.dotc.profile
from java.io import *
from .org.junit.Assert import *
from .org.junit import *

class FileUtilsTest:
    @Test def writeIsSame(): Unit =
        fileTest = File.createTempFile("FileUtilsTest", "t1").nn
        fileExpected = File.createTempFile("FileUtilsTest", "t2").nn
        sTest = FileUtils.newAsyncBufferedWriter(new FileWriter(fileTest), threadsafe = False)
        sExpected = new BufferedWriter(new FileWriter(fileExpected))

        def writeBoth(s: String, asChars: Boolean) =
            if (asChars):
                sTest.write(s.toCharArray)
                sExpected.write(s.toCharArray)
            else:
                sTest.write(s)
                sExpected.write(s)

        for i in 1 `to` 2000:
            writeBoth(s"line {i} text;", asChars = True)
            writeBoth(s"line {i} chars", asChars = False)
            sTest.newLine()
            sExpected.newLine()
        sTest.close()
        sExpected.close()
        assertEquals(fileExpected.length(), fileTest.length())
        expIn = new BufferedReader(new FileReader(fileExpected))
        testIn = new BufferedReader(new FileReader(fileTest))
        var exp := expIn.readLine()
        while (exp is not None):
            actual = testIn.readLine()
            assertEquals(exp, actual)
            exp := expIn.readLine()
        expIn.close()
        testIn.close()
        fileTest.delete()
        fileExpected.delete()

    @Ignore @Test def showPerformance(): Unit =
        #warmup
        for i in 1 `to` 1000: writeIsSame()
        fileTest = File.createTempFile("FileUtilsTest", "t1").nn
        fileExpected = File.createTempFile("FileUtilsTest", "t2").nn
        for i in 1 `to` 10:
            sTest = FileUtils.newAsyncBufferedWriter(fileTest.toPath.nn)
            sExpected = new BufferedWriter(new FileWriter(fileExpected))
            t1 = System.nanoTime()
            List.tabulate(10000): i =>
                sTest.write(s"line {i} text;")
                sTest.newLine()
            t2 = System.nanoTime()
            sTest.close()
            t3 = System.nanoTime()
            List.tabulate(10000): i =>
                sExpected.write(s"line {i} text;")
                sExpected.newLine()
            t4 = System.nanoTime()
            sExpected.close()
            println(s"async    took {t2 - t1} ns")
            println(s"buffered took {t4 - t3} ns")
            fileTest.delete()
            fileExpected.delete()
