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
    assert(output == "List(List(3, 21), 3, List(20, 30), 6, 4, 10, 11)\n", s"unexpected output: ${output}")
  }

}
