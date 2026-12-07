package cc

import org.junit.Test

class Test16Neg {

  @Test
  def testNegM1(): Unit = {
    val reporter = DotcInvocations.compileFilesInDir("testdata/set16Neg/m1")
    assert(reporter.hasErrors)
    val relatedToDirect = reporter.allErrors.exists(e => e.msg.message.contains("CpsDirect"))
    assert(relatedToDirect)
  }

  @Test
  def testNegM2(): Unit = {
    val reporter = DotcInvocations.compileFilesInDir("testdata/set16Neg/m2")
    assert(reporter.hasErrors)
    val relatedToDirect = reporter.allErrors.exists(e => e.msg.message.contains("CpsDirect"))
    assert(relatedToDirect)
  }

  // a try whose value is an async lambda, with an async finalizer
  // (https://github.com/dotty-cps-async/dotty-cps-async/issues/199)
  // (the plugin reports the error and rethrows the exception)
  private def checkTryLambdaAsyncFinalizer(dir: String): Unit = {
    val expected = "async finalizer is not supported"
    try
      val reporter = DotcInvocations.compileFilesInDir(dir)
      assert(reporter.hasErrors)
      assert(reporter.allErrors.exists(e => e.msg.message.contains(expected)))
    catch
      case ex: cps.plugin.CpsTransformException =>
        assert(ex.message.contains(expected), ex.message)
  }

  @Test
  def testNegTryLambdaAsyncFinalizerM3(): Unit =
    checkTryLambdaAsyncFinalizer("testdata/set16Neg/m3")

  @Test
  def testNegTryLambdaAsyncFinalizerNoCatchM4(): Unit =
    checkTryLambdaAsyncFinalizer("testdata/set16Neg/m4")

}
