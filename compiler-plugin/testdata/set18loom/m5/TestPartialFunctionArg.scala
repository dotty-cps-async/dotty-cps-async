package cpsloomtest

import cps.*
import cps.monads.{*,given}

import scala.annotation.experimental
import scala.concurrent.*
import scala.concurrent.duration.*
import org.junit.{Test,Ignore}
import org.junit.Assert.*

// https://github.com/dotty-cps-async/dotty-cps-async/issues/197
@experimental
class TestPartialFunctionArg {

  import scala.concurrent.ExecutionContext.Implicits.global

  def g(x: Int): Future[Int] = Future.successful(x * 10)

  // no shifted variant
  def collectP[A, B](xs: List[A])(pf: PartialFunction[A, B]): List[B] = xs.collect(pf)

  def definedP[A, B](xs: List[A])(pf: PartialFunction[A, B]): List[Boolean] = xs.map(pf.isDefinedAt)

  def runCollect(xs: List[Int])(using CpsDirect[Future]): List[Int] =
    collectP(xs) { case x if x > 1 => await(g(x)) }

  def runCollectMixed(xs: List[Int])(using CpsDirect[Future]): List[Int] =
    collectP(xs) {
      case 2          => await(g(2))
      case x if x > 2 => x
    }

  def runDefined(xs: List[Int])(using CpsDirect[Future]): List[Boolean] =
    definedP(xs) { case x if x > 1 => await(g(x)) }

  @Test
  def testAwaitInPartialFunction() = {
    val f = async[Future] { runCollect(List(1, 2, 3)) }
    assertEquals(List(20, 30), Await.result(f, 1.second))
  }

  @Test
  def testAwaitInOneCaseOfPartialFunction() = {
    val f = async[Future] { runCollectMixed(List(1, 2, 3)) }
    assertEquals(List(20, 3), Await.result(f, 1.second))
  }

  @Test
  def testIsDefinedAtFromCases() = {
    val f = async[Future] { runDefined(List(1, 2, 3)) }
    assertEquals(List(false, true, true), Await.result(f, 1.second))
  }

}
