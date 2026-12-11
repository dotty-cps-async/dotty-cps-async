package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{ Failure, Success }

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

  transparent inline def twiceCtx(g: Int ?=> Int): Int = g(using 1) + g(using 2)

  transparent inline def ignore(x: Int): Int = 1

  transparent inline def both(x: Int, y: Int): Int = x * 10 + y

  /** `c` fails with `message`. */
  def expectFailure[A](c: Future[A], message: String): Future[Unit] =
    c.transform {
      case Failure(ex) if ex.getMessage == message => Success(())
      case other => Failure(new AssertionError(s"the failure '$message' is expected, we have $other"))
    }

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

  // the proxy of a context function parameter stays a context function
  @Test def testContextFunctionParameter() = {
    val c = async[Future] {
      val r = twiceCtx(summon[Int] + List(1).map(x => { await(f(0, 0)); Future.successful(x) }).size)
      assert(r == 5, s"r=$r")
    }
    FutureCompleter(c)
  }

  // an async argument, which the body does not use, is awaited
  @Test def testUnusedAsyncArgument() = {
    val c = async[Future] {
      val r = ignore(await(Future.failed[Int](new RuntimeException("unused"))))
      r
    }
    FutureCompleter(expectFailure(c, "unused"))
  }

  @Test def testUnusedAsyncArgumentInArgument() = {
    val c = async[Future] {
      g2(ignore(await(Future.failed[Int](new RuntimeException("unused")))), 1)
    }
    FutureCompleter(expectFailure(c, "unused"))
  }

  // the async arguments are awaited in their order (with a lazy monad, the effects of the second one are after the first one)
  @Test def testAsyncArgumentsAwaitedInOrder(): Unit = {
    var log = Vector.empty[Int]
    def eff(x: Int): ComputationBound[Int] = Thunk(() => { log = log :+ x; ComputationBound.pure(x) })
    val c = async[ComputationBound] {
      both(await(eff(1)), await(eff(2)))
    }
    val r = c.run()
    assert(r == Success(12), s"r=$r")
    assert(log == Vector(1, 2), s"log=$log")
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
