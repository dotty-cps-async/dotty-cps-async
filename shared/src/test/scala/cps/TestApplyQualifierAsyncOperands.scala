package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The qualifier of a call is bound to a val before an async argument, and the argument itself is a flatMap (`await(a) +
  * await(b)`): the call is mapped over the result of the flatMap, not over the `F[_]` inside it.
  */
object TestApplyQualifierAsyncOperands {

  var initialized = false

  // has initialization code, so it is bound to a val before the argument
  object Q {
    initialized = true
    def g(i: Int): String = i.toString
    def g2(i: Int, j: Int): String = s"$i,$j"
  }

  def f(i: Int): Future[Int] = Future(i)

  def fs(i: Int): Future[String] = Future(i.toString)

}

class TestApplyQualifierAsyncOperands {

  import TestApplyQualifierAsyncOperands.*

  @Test def testTwoAwaits() = {
    val c = async[Future] {
      val r = Q.g(await(f(8)) + await(f(1)))
      assert(r == "9", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testThreeAwaits() = {
    val c = async[Future] {
      val r = Q.g(await(f(1)) + await(f(2)) * await(f(3)))
      assert(r == "7", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testSelectInOperand() = {
    val c = async[Future] {
      val r = Q.g(await(fs(8)).toInt + await(f(1)))
      assert(r == "9", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testNestedCall() = {
    val c = async[Future] {
      val r = Q.g(Q.g(await(f(8))).length + await(f(1)))
      assert(r == "2", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testTwoArguments() = {
    val c = async[Future] {
      val r = Q.g2(await(f(1)) + await(f(2)), await(f(3)) + await(f(4)))
      assert(r == "3,7", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testSelectFromResult() = {
    val c = async[Future] {
      val r = Q.g(await(f(8)) + await(f(4))).length + await(f(1))
      assert(r == 3, s"r=$r")
    }
    FutureCompleter(c)
  }

}
