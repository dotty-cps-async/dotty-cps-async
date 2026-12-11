package cpsloomtest

import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global
import cps.*
import cps.monads.{*, given}
import org.junit.Test

/** A binding of an inline call, which is changed by the runtime await (an argument of a method without a shifted variant),
  * while the inlined body is not (https://github.com/dotty-cps-async/dotty-cps-async/issues/228).
  */
object TestInlineCallRuntimeAwaitBinding {

  def applyTo(x: Int)(f: Int => Int): Int = f(x)

  transparent inline def twice(x: Int): Int = x + x

  def g2(a: Int, b: Int): Int = a * 10 + b

}

class TestInlineCallRuntimeAwaitBinding {

  import TestInlineCallRuntimeAwaitBinding.*

  @Test
  def testSelection(): Unit = {
    val f = async[Future] {
      twice(applyTo(1)(x => x + await(Future.successful(x))))
    }
    val r = Await.result(f, 30.seconds)
    assert(r == 4, s"r=$r")
  }

  @Test
  def testArgument(): Unit = {
    val f = async[Future] {
      g2(twice(applyTo(1)(x => x + await(Future.successful(x)))), 1)
    }
    val r = Await.result(f, 30.seconds)
    assert(r == 41, s"r=$r")
  }

  @Test
  def testByNameArgument(): Unit = {
    val f = async[Future] {
      (None: Option[Int]).getOrElse(twice(applyTo(1)(x => x + await(Future.successful(x)))))
    }
    val r = Await.result(f, 30.seconds)
    assert(r == 4, s"r=$r")
  }

}
