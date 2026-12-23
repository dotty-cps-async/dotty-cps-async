package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The qualifier of a call with an async argument is bound to a val before the argument. When the type of the call is a type
  * member of the qualifier, it should not refer to this val outside of the block which defines it
  * (https://github.com/dotty-cps-async/dotty-cps-async/issues/258).
  */
object TestApplyQualifierDependentResult {

  trait Base {
    type T
    def mk(i: Int): T
    extension (i: Int) def m: T = mk(i)
    extension (i: Int) def opt: Option[T] = Some(mk(i))
  }

  object O extends Base {
    type T = String
    def mk(i: Int): String = s" $i "
  }

  class C extends Base {
    type T = String
    def mk(i: Int): String = s" c$i "
  }

  def newC(): C = new C

  def f(i: Int): Future[Int] = Future(i)

}

class TestApplyQualifierDependentResult {

  import TestApplyQualifierDependentResult.*

  @Test def testSelectFromResult() = {
    val c = async[Future] {
      val r = O.m(await(f(1))).trim
      assert(r == "1", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testResultInVal() = {
    val c = async[Future] {
      val s = O.m(await(f(2)))
      val r = s.trim + s.length
      assert(r == "23", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testTypeArgument() = {
    val c = async[Future] {
      val r = O.opt(await(f(3))).map(_.trim).getOrElse("")
      assert(r == "3", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testUnstableQualifier() = {
    val c = async[Future] {
      val r = newC().m(await(f(4))).trim
      assert(r == "c4", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncAfterCall() = {
    val c = async[Future] {
      val r = O.m(await(f(5))).trim + await(f(6)) + O.m(await(f(7))).trim
      assert(r == "567", s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testNestedCall() = {
    val c = async[Future] {
      val r = O.m(O.m(await(f(9))).trim.toInt).trim
      assert(r == "9", s"r=$r")
    }
    FutureCompleter(c)
  }

}
