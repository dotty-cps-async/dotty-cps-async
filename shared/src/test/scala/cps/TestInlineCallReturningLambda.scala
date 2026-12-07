package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** An `await` in an argument of an inline call, which returns a lambda: the inlined term has an async binding and a lambda
  * as the result (https://github.com/dotty-cps-async/dotty-cps-async/issues/191).
  */
object TestInlineCallReturningLambda {

  transparent inline def mk(k: Int): Int => Int = x => x + k

  transparent inline def byVal(h: Int => Int): Int = h(3)

  transparent inline def byValTwice(h: Int => Int): Int = h(1) * 10 + h(2)

  transparent inline def byName(h: => Int => Int): Int = h(3)

  transparent inline def byNameTwice(h: => Int => Int): Int = h(1) * 10 + h(2)

  transparent inline def passOn(h: Int => Int): List[Int] = List(1, 2).map(h)

  transparent inline def twice(x: Int): Int = x + x

  transparent inline def mkA(k: Int, g: Int => Int): Int => Int = x => g(x) + k

  transparent inline def mkF(k: Int)(inline g: Int => Int): Int => Int = x => g(x) + k

}

class TestInlineCallReturningLambda {

  import TestInlineCallReturningLambda.*

  var n = 0

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  def g(): Future[Int] = { n += 1; Future.successful(n) }

  def next(): Int = { n += 1; n }

  @Test def testValueParameter() = {
    val c = async[Future] {
      val r = byVal(mk(await(f(1, 2))))
      assert(r == 6, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testValueParameterEvaluatedOnce() = {
    val c = async[Future] {
      n = 0
      val r = byValTwice(mk(await(g())))
      assert(r == 23, s"r=$r")
      assert(n == 1, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testByNameParameter() = {
    val c = async[Future] {
      val r = byName(mk(await(f(1, 2))))
      assert(r == 6, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testByNameParameterEvaluatedAtEachReference() = {
    val c = async[Future] {
      n = 0
      val r = byNameTwice(mk(await(g())))
      assert(r == 24, s"r=$r")
      assert(n == 2, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testProxyAsFunctionValue() = {
    val c = async[Future] {
      val r = passOn(mk(await(f(1, 2))))
      assert(r == List(4, 5), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testLocalVal() = {
    val c = async[Future] {
      val h = mk(await(f(1, 2)))
      val r = h(3)
      assert(r == 6, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testArgumentOfHigherOrderFunction() = {
    val c = async[Future] {
      val r = List(1, 2).map(mk(await(f(1, 2))))
      assert(r == List(4, 5), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testSyncArgument() = {
    val c = async[Future] {
      val r = byVal(mk(1)) + await(f(1, 2))
      assert(r == 7, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testSyncArgumentWithBinding() = {
    val c = async[Future] {
      n = 1
      // not a literal: the inliner binds it to a proxy
      val r = byValTwice(mk(next())) + await(f(0, 0))
      assert(r == 34, s"r=$r")
      assert(n == 2, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testBranchOfIf() = {
    val c = async[Future] {
      n = 0
      val h = if (n == 0) mk(next()) else (y: Int) => y + 2
      val r = h(3) + await(f(0, 0))
      assert(r == 4, s"r=$r")
    }
    FutureCompleter(c)
  }

  // the inline call returns an async lambda

  @Test def testAsyncLambdaValueParameter() = {
    val c = async[Future] {
      val r = byVal(mkA(1, y => await(f(y, 1))))
      assert(r == 5, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncLambdaByNameParameter() = {
    val c = async[Future] {
      val r = byName(mkA(1, y => await(f(y, 1))))
      assert(r == 5, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncLambdaWithBinding() = {
    val c = async[Future] {
      n = 0
      // `next()` is bound to a proxy in the inlined call, the lambda body (an inline parameter) is async
      val r = byVal(mkF(next())(y => await(f(y, 1))))
      assert(r == 5, s"r=$r")
      assert(n == 1, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncLambdaWithBindingByNameEvaluatedAtEachReference() = {
    val c = async[Future] {
      n = 0
      val r = byNameTwice(mkF(next())(y => await(f(y, 1))))
      assert(r == 35, s"r=$r")
      assert(n == 2, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncLambdaProxyAsFunctionValue() = {
    val c = async[Future] {
      val r = passOn(mkA(1, y => await(f(y, 10))))
      assert(r == List(12, 13), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncArgumentWithClosure() = {
    val c = async[Future] {
      val r = twice(await(f(1, 2)) + List(1).map(x => x + 1).sum)
      assert(r == 10, s"r=$r")
    }
    FutureCompleter(c)
  }

}
