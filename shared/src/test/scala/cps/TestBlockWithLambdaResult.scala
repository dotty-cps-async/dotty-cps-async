package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The statements of a block, which ends with a lambda, are evaluated once, with the block (not at each call of the lambda). See
  * https://github.com/dotty-cps-async/dotty-cps-async/issues/210
  */
class TestBlockWithLambdaResult {

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  @Test def testValWithBlock() = {
    var log = ""
    val c = async[Future] {
      val h = { log += "block"; (x: Int) => x + 1 }
      val r = h(1) + h(2) + await(f(0, 0))
      assert(r == 5, s"r=$r")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testArgumentWithBlock() = {
    var log = ""
    val c = async[Future] {
      val r = List(1, 2, 3).map { log += "block"; val k = 1; x => x + k }
      val s = r.sum + await(f(0, 0))
      assert(s == 9, s"s=$s")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

  // the body of an inline method
  @Test def testInlineCallWithBlock() = {
    val c = async[Future] {
      TestBlockWithLambdaResult.log = ""
      val r = TestBlockWithLambdaResult.twice(TestBlockWithLambdaResult.mk(TestBlockWithLambdaResult.compute())) + await(f(0, 0))
      assert(r == 23, s"r=$r")
      assert(TestBlockWithLambdaResult.log == "mk", s"log=${TestBlockWithLambdaResult.log}")
    }
    FutureCompleter(c)
  }

  @Test def testPartialFunctionWithBlock() = {
    var log = ""
    val c = async[Future] {
      val r = List(1, 2, 3).collect { log += "block"; val k = 1; { case x if x > k => x * 10 } }
      val s = r.sum + await(f(0, 0))
      assert(s == 50, s"s=$s")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

}

object TestBlockWithLambdaResult {

  var log = ""

  def compute(): Int = 1

  transparent inline def mk(k: Int): Int => Int = { log += "mk"; x => x + k }

  transparent inline def twice(h: Int => Int): Int = h(1) * 10 + h(2)

}
