package cpsloomtest

import cps.*
import cps.monads.{*,given}

import scala.annotation.experimental
import scala.concurrent.*
import scala.concurrent.duration.*
import org.junit.{Test,Ignore}
import org.junit.Assert.*

// a try whose value is an async lambda, as an argument of a method without a shifted variant (runtime await):
// the try is evaluated once, when the lambda is created
// https://github.com/dotty-cps-async/dotty-cps-async/issues/199
@experimental
class TestTryLambdaArg {

  import scala.concurrent.ExecutionContext.Implicits.global

  def g(x: Int): Future[Int] = Future.successful(x)

  def mayFail(doFail: Boolean): Unit = if doFail then throw new RuntimeException("in try")

  // no shifted variant
  def applyTwice(f: Int => Int): Int = f(1) * 10 + f(2)

  def run(doFail: Boolean, log: StringBuilder)(using CpsDirect[Future]): Int =
    applyTwice(
      try {
        log.append("try;")
        mayFail(doFail)
        (x: Int) => x + await(g(1))
      } catch {
        case e: RuntimeException => (x: Int) => x + await(g(100))
      } finally {
        log.append("finally;")
      }
    )

  @Test
  def testTryLambda() = {
    val log = new StringBuilder
    val f = async[Future] { run(false, log) }
    assertEquals(23, Await.result(f, 1.second))
    assertEquals("try;finally;", log.toString)
  }

  @Test
  def testTryLambdaFromCatch() = {
    val log = new StringBuilder
    val f = async[Future] { run(true, log) }
    assertEquals(1112, Await.result(f, 1.second))
    assertEquals("try;finally;", log.toString)
  }

}
