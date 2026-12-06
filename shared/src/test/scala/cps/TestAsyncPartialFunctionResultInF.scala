package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** Async partial function with the result in the monad: the result of each case is flattened, and elements without a matching
  * case are skipped. See https://github.com/dotty-cps-async/dotty-cps-async/issues/157
  */
class TestAsyncPartialFunctionResultInF {

  def g(x: Int): Future[Int] = Future.successful(x * 10)

  @Test def testCollectWithGuard() = {
    val c = async[Future] {
      val r = List(1, 2, 3).collect { case x if x > 1 => { val y = await(g(x)); Future.successful(y) } }
      val values = await(Future.sequence(r))
      assert(values == List(20, 30), s"values=$values")
    }
    FutureCompleter(c)
  }

  @Test def testCollectWithTypeTest() = {
    val c = async[Future] {
      val r = List[Any](1, "a", 2).collect { case x: Int => { val y = await(g(x)); Future.successful(y + 1) } }
      val values = await(Future.sequence(r))
      assert(values == List(11, 21), s"values=$values")
    }
    FutureCompleter(c)
  }

  // a function literal where a partial function is expected: the partial function is defined everywhere
  @Test def testCollectWithFunctionLiteral() = {
    val c = async[Future] {
      val r = List(1, 2).collect(x => { val y = await(g(x)); Future.successful(y) })
      val values = await(Future.sequence(r))
      assert(values == List(10, 20), s"values=$values")
    }
    FutureCompleter(c)
  }

  // the case is changed (the inner lambda is unshifted), but stays sync
  @Test def testCollectWithChangedSyncCase() = {
    val c = async[Future] {
      val r = List(1, 2).collect { case x if x > 1 => List(x).map(y => { await(g(y)); Future.successful(y) }) }
      val values = await(Future.sequence(r.flatten))
      // the inner lambda returns `Future.successful(y)`, after awaiting `g(y)`
      assert(values == List(2), s"values=$values")
    }
    FutureCompleter(c)
  }

  // a method without a shifted variant: the partial function is unshifted (`flatten` in each case)
  // https://github.com/dotty-cps-async/dotty-cps-async/issues/159
  def collectF[A, B](xs: List[A])(pf: PartialFunction[A, Future[B]]): List[Future[B]] = xs.collect(pf)

  @Test def testNoShiftedVariantWithGuard() = {
    val c = async[Future] {
      val r = collectF(List(1, 2, 3)) { case x if x > 1 => { val y = await(g(x)); Future.successful(y) } }
      val values = await(Future.sequence(r))
      assert(values == List(20, 30), s"values=$values")
    }
    FutureCompleter(c)
  }

  @Test def testNoShiftedVariantWithTypeTest() = {
    val c = async[Future] {
      val r = collectF(List[Any](1, "a", 2)) {
        case x: Int                 => { val y = await(g(x)); Future.successful(y + 1) }
        case s: String if s.isEmpty => Future.successful(0)
      }
      val values = await(Future.sequence(r))
      assert(values == List(11, 21), s"values=$values")
    }
    FutureCompleter(c)
  }

  @Test def testNoShiftedVariantIsDefinedAt() = {
    def definedAt(pf: PartialFunction[Int, Future[Int]]): List[Boolean] = List(1, 2).map(pf.isDefinedAt)
    val c = async[Future] {
      val r = definedAt { case x if x > 1 => { val y = await(g(x)); Future.successful(y) } }
      assert(r == List(false, true), s"r=$r")
    }
    FutureCompleter(c)
  }

  // a function literal where a partial function is expected: defined everywhere
  @Test def testNoShiftedVariantWithFunctionLiteral() = {
    def definedAt(pf: PartialFunction[Int, Future[Int]]): List[Boolean] = List(1, 2).map(pf.isDefinedAt)
    val c = async[Future] {
      val d = definedAt(x => { val y = await(g(x)); Future.successful(y) })
      assert(d == List(true, true), s"d=$d")
      val r = collectF(List(1, 2))(x => { val y = await(g(x)); Future.successful(y) })
      val values = await(Future.sequence(r))
      assert(values == List(10, 20), s"values=$values")
    }
    FutureCompleter(c)
  }

}
