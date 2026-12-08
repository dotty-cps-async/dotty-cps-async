package cc

import org.junit.Test

class Test26LiteralWiden {

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/167 (compiled with -Ycheck:all)
  @Test
  def testCompileAndRunLiteralWiden_m1(): Unit = {
    val dotcInvocations = new DotcInvocations()

    val (code, output) = dotcInvocations.compileAndRunFilesInDirJVM(
      "testdata/set26literalWiden/m1",
      "testdata/set26literalWiden/m1-classes",
      "cpstest.Test26m1"
    )

    val reporter = dotcInvocations.reporter
    println("summary: " + reporter.summary)

    assert(reporter.allErrors.isEmpty, "There should be no errors")

    println(s"output=${output}")
    assert(output == "List(a, b, b, 1, 2, true, a, b, a, h)\n", s"unexpected output: ${output}")
  }

}
