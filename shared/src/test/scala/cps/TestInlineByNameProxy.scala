package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** An `await` in an argument passed to a by-name parameter of a `transparent inline` method: the inliner binds it to a
  * proxy def (https://github.com/dotty-cps-async/dotty-cps-async/issues/188).
  */
object TestInlineByNameProxy {

  transparent inline def twice(x: => Int): Int = x + x

  transparent inline def cond(c: Boolean, x: => Int): Int = if (c) x else 0

  transparent inline def byName(h: => Int => Int): Int = h(3)

  transparent inline def byNameValue(h: => Int => Int): List[Int] = List(1, 2).map(h)

  transparent inline def inLambda(x: => Int): List[Int] = List(1, 2).map(y => x + y)

  transparent inline def twoParams(x: => Int, y: => Int): Int = y * 10 + x

  transparent inline def asAny(x: => Any): String = x.toString + "!"

}

class TestInlineByNameProxy {

  import TestInlineByNameProxy.*

  var n = 0

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  def g(): Future[Int] = { n += 1; Future.successful(n) }

  transparent inline def member(x: => Int): Int = x + n

  @Test def testValue() = {
    val c = async[Future] {
      val r = twice(await(f(1, 2)))
      assert(r == 6, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testEvaluatedAtEachReference() = {
    val c = async[Future] {
      n = 0
      val s = twice(await(g()))
      assert(s == 3, s"s=$s")
      assert(n == 2, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testNotEvaluatedWhenUnused() = {
    val c = async[Future] {
      n = 0
      val r = cond(false, await(g())) + cond(true, await(f(3, 4)))
      assert(r == 7, s"r=$r")
      assert(n == 0, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testLambdaApply() = {
    val c = async[Future] {
      val r = byName(x => await(f(x, 1)))
      assert(r == 4, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testLambdaAsFunctionValue() = {
    val c = async[Future] {
      val r = byNameValue(x => await(f(x, 10)))
      assert(r == List(11, 12), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testInNestedLambda() = {
    val c = async[Future] {
      n = 0
      val r = inLambda(await(g()))
      assert(r == List(2, 4), s"r=$r")
      assert(n == 2, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testTwoParams() = {
    val c = async[Future] {
      n = 0
      // y is evaluated first
      val r = twoParams(await(g()), await(g()))
      assert(r == 12, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testMember() = {
    val c = async[Future] {
      n = 5
      val r = member(await(f(1, 2)))
      assert(r == 8, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testSyncArgumentWithAwaitInOther() = {
    val c = async[Future] {
      n = 0
      val r = twoParams({ n += 1; n }, await(f(1, 2)))
      assert(r == 31, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testValFollowedByStatements() = {
    val c = async[Future] {
      val a = twice(await(f(1, 2)))
      val b = await(f(a, 1))
      assert(b == 7, s"b=$b")
    }
    FutureCompleter(c)
  }

  @Test def testWiderParameterType() = {
    val c = async[Future] {
      val r = asAny(await(f(1, 2)))
      assert(r == "3!", s"r=$r")
    }
    FutureCompleter(c)
  }

}
