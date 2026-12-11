package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The call of an inline method, whose binding is changed by the transformation, while the inlined body is not: the body refers
  * to the new binding (https://github.com/dotty-cps-async/dotty-cps-async/issues/228). Here the binding is a list, built by `map`
  * with a lambda, whose result is in the monad: the lambda is unshifted, the binding stays sync.
  */
object TestInlineCallChangedBinding {

  transparent inline def twiceL(l: List[Future[Int]]): List[Future[Int]] = l ++ l

  transparent inline def twiceByName(l: => List[Future[Int]]): List[Future[Int]] = l ++ l

  transparent inline def plus(k: Int): Int => Int = x => x + k

  class Ops {
    def ap2(l: List[Future[Int]], g: Int => Int): Int = g(l.size)
    def ap2_async[F[_]](m: CpsMonad[F], l: List[Future[Int]], g: Int => F[Int]): F[Int] = g(l.size)
  }

}

class TestInlineCallChangedBinding {

  import TestInlineCallChangedBinding.*

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  def g2(a: Int, b: Int): Int = a * 10 + b

  var n = 0

  @Test def testSelection() = {
    val c = async[Future] {
      val r = twiceL(List(1).map(x => { await(f(0, 0)); Future.successful(x) })).size
      assert(r == 2, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testValRightPart() = {
    val c = async[Future] {
      val l = twiceL(List(1).map(x => { await(f(0, 0)); Future.successful(x) }))
      assert(l.size == 2, s"l=$l")
    }
    FutureCompleter(c)
  }

  @Test def testByNameParameterOfInlineMethod() = {
    val c = async[Future] {
      val r = twiceByName(List(1).map(x => { await(f(0, 0)); Future.successful(x) })).size
      assert(r == 2, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testArgument() = {
    val c = async[Future] {
      val r = g2(twiceL(List(1).map(x => { await(f(0, 0)); Future.successful(x) })).size, 1)
      assert(r == 21, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testArgumentBeforeAsyncArgument() = {
    val c = async[Future] {
      val r = g2(twiceL(List(1).map(x => { await(f(0, 0)); Future.successful(x) })).size, await(f(1, 0)))
      assert(r == 21, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testArgumentOfShiftedCall() = {
    val ops = Ops()
    val c = async[Future] {
      val r = ops.ap2(twiceL(List(1).map(x => { await(f(0, 0)); Future.successful(x) })), y => await(f(y, 0)))
      assert(r == 2, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testLambdaResultArgument() = {
    val c = async[Future] {
      val r = List(1, 2).map(plus(List(1).map(x => { await(f(0, 0)); Future.successful(x) }).size))
      assert(r == List(2, 3), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testByNameArgument() = {
    val c = async[Future] {
      val r = (None: Option[Int]).getOrElse(twiceL(List(1).map(x => { await(f(0, 0)); Future.successful(x) })).size)
      assert(r == 2, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testByNameArgumentNotEvaluated() = {
    val c = async[Future] {
      n = 0
      val r = (Some(5): Option[Int]).getOrElse(twiceL(List(1).map(x => { n += 1; await(f(0, 0)); Future.successful(x) })).size)
      assert(r == 5, s"r=$r")
      assert(n == 0, s"n=$n")
    }
    FutureCompleter(c)
  }

  // not an inline call: a by-name argument, which is changed and stays sync
  @Test def testByNameArgumentWithoutInlineCall() = {
    val c = async[Future] {
      val r = (None: Option[Int]).getOrElse(List(1).map(x => { await(f(0, 0)); Future.successful(x) }).size)
      assert(r == 1, s"r=$r")
    }
    FutureCompleter(c)
  }

}
