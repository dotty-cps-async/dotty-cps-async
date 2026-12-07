package cpstest

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** A block with statements, whose result is an async lambda or an async partial function, as an argument: the statements are
  * evaluated once, the partial function stays a partial function. (The macro reports such a block as not supported.) See
  * https://github.com/dotty-cps-async/dotty-cps-async/issues/196
  */
class TestBlockWithAsyncLambdaResult {

  def g(x: Int): Future[Int] = Future.successful(x * 10)

  // a method without a shifted variant
  def collectF[A, B](xs: List[A])(pf: PartialFunction[A, Future[B]]): List[Future[B]] = xs.collect(pf)

  @Test def testCollectPartialFunctionResultInF() = {
    var log = ""
    val c = async[Future] {
      val r = List(1, 2, 3).collect {
        log += "block"
        val k = 1
        { case x if x > k => { val y = await(g(x)); Future.successful(y) } }
      }
      val values = await(Future.sequence(r))
      assert(values == List(20, 30), s"values=$values")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testNoShiftedVariantPartialFunctionResultInF() = {
    var log = ""
    val c = async[Future] {
      val r = collectF(List(1, 2, 3)) {
        log += "block"
        val k = 1
        { case x if x > k => { val y = await(g(x)); Future.successful(y) } }
      }
      val values = await(Future.sequence(r))
      assert(values == List(20, 30), s"values=$values")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testNoShiftedVariantIsDefinedAt() = {
    def definedAt(pf: PartialFunction[Int, Future[Int]]): List[Boolean] = List(1, 2).map(pf.isDefinedAt)
    val c = async[Future] {
      val r = definedAt {
        val k = 1
        { case x if x > k => { val y = await(g(x)); Future.successful(y) } }
      }
      assert(r == List(false, true), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testCollectPartialFunction() = {
    var log = ""
    val c = async[Future] {
      val values = List(1, 2, 3).collect {
        log += "block"
        val k = 1
        { case x if x > k => await(g(x)) }
      }
      assert(values == List(20, 30), s"values=$values")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testMapLambda() = {
    var log = ""
    val c = async[Future] {
      val values = List(1, 2, 3).map {
        log += "block"
        val k = 1
        x => await(g(x)) + k
      }
      assert(values == List(11, 21, 31), s"values=$values")
      assert(log == "block", s"log=$log")
    }
    FutureCompleter(c)
  }

}
