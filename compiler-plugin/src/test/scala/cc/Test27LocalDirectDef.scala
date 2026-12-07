package cc

import org.junit.Test

class Test27LocalDirectDef {

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/175 (compiled with -Ycheck:all)
  @Test
  def testCompileAndRunLocalDirectDef_m1(): Unit = {
    val dotcInvocations = new DotcInvocations()

    val (code, output) = dotcInvocations.compileAndRunFilesInDirJVM(
      "testdata/set27localDirectDef/m1",
      "testdata/set27localDirectDef/m1-classes",
      "cpstest.Test27m1"
    )

    val reporter = dotcInvocations.reporter
    println("summary: " + reporter.summary)

    assert(reporter.allErrors.isEmpty, "There should be no errors")

    println(s"output=${output}")
    assert(output == "List(List(3, 21), 3, List(20, 30), 6, 4, List(3, 21), 10, 10, 11, 13)\n", s"unexpected output: ${output}")
  }

  // direct-style methods of another compilation unit, one with a context function result (compiled with -Ycheck:all)
  @Test
  def testCompileAndRunOtherUnit_m2(): Unit = {
    val libDir = "testdata/set27localDirectDef/lib"
    DotcInvocations.succesfullyCompileFilesInDir(libDir)
    val classpath1 = s"${libDir}-classes:${DotcInvocations.testClassPath}"
    val m2Dir = "testdata/set27localDirectDef/m2"
    DotcInvocations.succesfullyCompileFilesInDir(m2Dir, DotcInvocationArgs(extraDotcArgs = List("-classpath", classpath1)))
    val (code, output) = DotcInvocations.runJVMInClasspath("cpstest.Test27m2", s"${m2Dir}-classes:${classpath1}")
    assert(output == "List(5, 11)\n", s"unexpected output: ${output}")
  }

}
