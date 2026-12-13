package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The call of an inline method on an async receiver (`new Runner(await(fCtx()))`), whose body has types which depend on the
  * receiver (`ctx.T` with `val ctx` of the class). The binding of the receiver is awaited into a new val, and the types in the
  * inlined body are changed to refer to it, also when the body refers to the receiver only in types
  * (https://github.com/dotty-cps-async/dotty-cps-async/issues/246).
  */
object TestInlineAwaitedReceiverDependentTypes {

  class Ctx(val v: Int) {
    type T
    def mk(x: Int): T = x.asInstanceOf[T]
    def get(t: T): Int = t.asInstanceOf[Int]
  }

  class Runner(val ctx: Ctx) {

    transparent inline def run[R](inline f: ctx.T => R): R = f(ctx.mk(ctx.v))

    transparent inline def twice: Int = {
      val t: ctx.T = ctx.mk(ctx.v)
      ctx.get(t) * 2
    }

    transparent inline def matchOpt: Int =
      Option(ctx.mk(ctx.v)) match {
        case Some(x) => ctx.get(x)
        case None    => 0
      }

    transparent inline def nested: Int = {
      val t: ctx.T = ctx.mk(ctx.v)
      List(1, 2).map(_ => ctx.get(t)).sum
    }

    inline def putT(x: ctx.T): Int = ctx.get(x) + 10

    transparent inline def twicePut: Int = putT(ctx.mk(ctx.v)) * 2

    // the body refers to the receiver only in a type
    transparent inline def typeOnly: Int = {
      val o: Option[ctx.T] = None
      o.size
    }

  }

  def fCtx(v: Int): Future[Ctx] = Future(Ctx(v))

}

class TestInlineAwaitedReceiverDependentTypes {

  import TestInlineAwaitedReceiverDependentTypes.*

  @Test def testInlineLambdaParam() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(1))).run(t => t.asInstanceOf[Int] + 1)
      assert(r == 2, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testLocalVal() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(2))).twice
      assert(r == 4, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAwaitInInlineLambda() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(1))).run(t => await(Future(t.asInstanceOf[Int] + 10)) + 1)
      assert(r == 12, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testMatch() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(3))).matchOpt
      assert(r == 3, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testMatchInInlineLambda() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(3))).run { t =>
        Option(t) match {
          case Some(x) => x.asInstanceOf[Int] + 1
          case None    => 0
        }
      }
      assert(r == 4, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testNestedLambda() = {
    val c = async[Future] {
      val r1 = new Runner(await(fCtx(2))).nested
      val r2 = new Runner(await(fCtx(3))).run(t => List(1, 2).map(_ => t.asInstanceOf[Int]).sum)
      assert(r1 == 4, s"r1=$r1")
      assert(r2 == 6, s"r2=$r2")
    }
    FutureCompleter(c)
  }

  @Test def testNestedAwaitedReceivers() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(1))).run(t => new Runner(await(fCtx(2))).run(u => t.asInstanceOf[Int] * 10 + u.asInstanceOf[Int]))
      assert(r == 12, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testNestedInlineCall() = {
    val c = async[Future] {
      val r = new Runner(await(fCtx(1))).twicePut
      assert(r == 22, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testReceiverOnlyInType() = {
    var log = List.empty[String]
    val c = async[Future] {
      val r = new Runner(await { log = "ctx" :: log; fCtx(1) }).typeOnly
      log = "after" :: log
      assert(r == 0, s"r=$r")
      assert(log == List("after", "ctx"), s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testAwaitInReceiverArgument() = {
    var log = List.empty[String]
    val c = async[Future] {
      val r = new Runner(Ctx(await { log = "ctx" :: log; Future(5) })).twice
      log = "after" :: log
      assert(r == 10, s"r=$r")
      assert(log == List("after", "ctx"), s"log=$log")
    }
    FutureCompleter(c)
  }

}
