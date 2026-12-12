package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.FutureAsyncMonadAPI
import cps.util.FutureCompleter

/** The call of an inline method, whose binding is a call with a lazy val as an argument: `new InferAsyncArg(m)` of an inner
  * `async[F]`, with the monad `m` given by a lazy val (as `given catsIO` of cps-async-connect-cats-effect), and `new Runner(c)`
  * with a lazy val `c`. The binding is not changed by the transformation (the argument is not cast to its singleton type), and
  * the types in the inlined body, which refer to the binding, stay valid
  * (https://github.com/dotty-cps-async/dotty-cps-async/issues/244).
  */
object TestInlineCallLazyValArgument {

  // a lazy val, not `cps.monads.given`: `FutureAsyncMonad(using ec)` is a call
  given lazyFutureMonad: FutureAsyncMonadAPI = new FutureAsyncMonadAPI

  lazy val lazyCtx: Ctx = Ctx(1)

  class Ctx(val v: Int) {
    type T
    def mk(x: Int): T = x.asInstanceOf[T]
  }

  class Runner(val ctx: Ctx) {
    transparent inline def run[R](inline f: ctx.T => R): R = f(ctx.mk(ctx.v))
  }

  def each[A, B](xs: List[A])(f: A => Future[B]): Future[List[B]] = Future.sequence(xs.map(f))

  extension [A](xs: List[A]) def eachE[B](f: A => Future[B]): Future[List[B]] = Future.sequence(xs.map(f))

}

class TestInlineCallLazyValArgument {

  import TestInlineCallLazyValArgument.{ *, given }

  @Test def testAsyncInLambdaArgument() = {
    val xs = List("a", "bb")
    val c = async[Future] {
      val r = each(xs) { x => async[Future] { x.length } }.await
      assert(r == List(1, 2), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncWithAwaitInExtensionLambdaArgument() = {
    val xs = List("a", "bb")
    val c = async[Future] {
      val r = xs.eachE { x => async[Future] { x.length + await(Future(10)) } }.await
      assert(r == List(11, 12), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAwaitOfAsync() = {
    val c = async[Future] {
      val r = async[Future] { await(Future(1)) + 1 }.await
      assert(r == 2, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncAsValue() = {
    val c = async[Future] {
      val f = async[Future] { 2 }
      val r = await(f) + await(Future(1))
      assert(r == 3, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testInlineReceiverWithAsyncLambda() = {
    val c = async[Future] {
      val r = new Runner(lazyCtx).run(t => t.asInstanceOf[Int] + await(Future(10)))
      assert(r == 11, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testInlineReceiverAfterAwait() = {
    val c = async[Future] {
      val n = await(Future(10))
      val r = new Runner(lazyCtx).run(t => t.asInstanceOf[Int] + n)
      assert(r == 11, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testInlineReceiverInLambdaArgument() = {
    val xs = List("a", "bb")
    val c = async[Future] {
      val r = each(xs) { x => Future(new Runner(lazyCtx).run(t => t.asInstanceOf[Int] + x.length)) }.await
      assert(r == List(2, 3), s"r=$r")
    }
    FutureCompleter(c)
  }

}
