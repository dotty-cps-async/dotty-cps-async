package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{ Failure, Success }

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The arguments of an inline call are evaluated in their order: an async argument is awaited before the next arguments are
  * evaluated (https://github.com/dotty-cps-async/dotty-cps-async/issues/229).
  */
object TestInlineCallAsyncArgumentsOrder {

  transparent inline def two(a: Int, b: Int): Int = a * 10 + b

  transparent inline def applyTo(x: Int, g: Int => Int): Int = g(x)

  transparent inline def addByName(x: Int, y: => Int): Int = x * 10 + y

  transparent inline def adder(k: Int): Int => Int = x => x + k

  transparent inline def sizePlus(x: Int, y: Int, l: List[Future[Int]]): Int = x * 100 + y * 10 + l.size

  transparent inline def applyTo2(x: Int, y: Int, g: Int => Int): Int = g(x * 10 + y)

  transparent inline def mkA(k: Int, g: Int => Int): Int => Int = x => g(x) + k

  def g2(a: Int, b: Int): Int = a * 10 + b

  /** `c` fails with `message`. */
  def expectFailure[A](c: Future[A], message: String): Future[Unit] =
    c.transform {
      case Failure(ex) if ex.getMessage == message => Success(())
      case other => Failure(new AssertionError(s"the failure '$message' is expected, we have $other"))
    }

}

class TestInlineCallAsyncArgumentsOrder {

  import TestInlineCallAsyncArgumentsOrder.*

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  def boom(): Future[Int] = Future.failed[Int](new RuntimeException("boom"))

  var log = Vector.empty[Int]

  def logged(x: Int): Int = { log = log :+ x; x }

  // a sync argument after a failed async one is not evaluated
  @Test def testSyncArgumentAfterFailedAsyncArgument() = {
    log = Vector.empty
    val c = async[Future] {
      two(await(boom()), logged(2))
    }
    FutureCompleter(expectFailure(c, "boom").map(_ => assert(log.isEmpty, s"log=$log")))
  }

  // with a lazy monad, the effects of a sync argument are after the effects of an earlier async one
  @Test def testSyncArgumentAfterAsyncArgumentLazyMonad(): Unit = {
    log = Vector.empty
    def eff(x: Int): ComputationBound[Int] = Thunk(() => { log = log :+ x; ComputationBound.pure(x) })
    val c = async[ComputationBound] {
      two(await(eff(1)), logged(2))
    }
    val r = c.run()
    assert(r == Success(12), s"r=$r")
    assert(log == Vector(1, 2), s"log=$log")
  }

  // the value of an async argument is created after the await of an earlier one: an eager `Future` is not started
  @Test def testAsyncArgumentAfterFailedAsyncArgument() = {
    log = Vector.empty
    val c = async[Future] {
      two(await(boom()), await({ logged(2); f(2, 0) }))
    }
    FutureCompleter(expectFailure(c, "boom").map(_ => assert(log.isEmpty, s"log=$log")))
  }

  @Test def testInArgumentOfCall() = {
    log = Vector.empty
    val c = async[Future] {
      g2(two(await(boom()), logged(2)), 1)
    }
    FutureCompleter(expectFailure(c, "boom").map(_ => assert(log.isEmpty, s"log=$log")))
  }

  @Test def testInByNameArgument() = {
    log = Vector.empty
    val c = async[Future] {
      (None: Option[Int]).getOrElse(two(await(boom()), logged(2)))
    }
    FutureCompleter(expectFailure(c, "boom").map(_ => assert(log.isEmpty, s"log=$log")))
  }

  @Test def testResult() = {
    log = Vector.empty
    val c = async[Future] {
      val r = two(await(f(1, 0)), logged(2))
      assert(r == 12, s"r=$r")
      assert(log == Vector(2), s"log=$log")
    }
    FutureCompleter(c)
  }

  // an async lambda after an async argument
  @Test def testAsyncLambdaAfterAsyncArgument() = {
    val c = async[Future] {
      val r = applyTo(await(f(1, 0)), y => y + await(f(0, 2)))
      assert(r == 3, s"r=$r")
    }
    FutureCompleter(c)
  }

  // an async by-name argument after an async argument
  @Test def testAsyncByNameAfterAsyncArgument() = {
    log = Vector.empty
    val c = async[Future] {
      val r = addByName(await(f(1, 0)), await(f(0, 2)) + logged(3))
      assert(r == 15, s"r=$r")
      assert(log == Vector(3), s"log=$log")
    }
    FutureCompleter(c)
  }

  // a changed sync argument (a list built by `map` with an unshifted lambda) after an async argument and an unchanged one
  @Test def testChangedSyncArgumentAfterAsyncArgument() = {
    log = Vector.empty
    val c = async[Future] {
      val r = sizePlus(await(f(1, 0)), logged(2), List(1, 2).map(x => { await(f(0, 0)); Future.successful(x) }))
      assert(r == 122, s"r=$r")
      assert(log == Vector(2), s"log=$log")
    }
    FutureCompleter(c)
  }

  // an inline call, which returns an async lambda, after an async argument and an unchanged one
  @Test def testInlineCallReturningAsyncLambdaAfterAsyncArgument() = {
    log = Vector.empty
    val c = async[Future] {
      val r = applyTo2(await(f(1, 0)), logged(2), mkA(1, y => y + await(f(0, 2))))
      assert(r == 15, s"r=$r")
      assert(log == Vector(2), s"log=$log")
    }
    FutureCompleter(c)
  }

  // an inline call, which returns a lambda, with an async argument
  @Test def testLambdaResult() = {
    val c = async[Future] {
      val r = List(1, 2).map(adder(await(f(1, 0))))
      assert(r == List(2, 3), s"r=$r")
    }
    FutureCompleter(c)
  }

}
