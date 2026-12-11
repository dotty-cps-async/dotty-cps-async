package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** The call of an inline method with bindings (`Inlined(call, bindings, body)`) as an argument of a method: the bindings are
  * evaluated with the argument, and the argument can refer to them
  * (https://github.com/dotty-cps-async/dotty-cps-async/issues/216).
  */
object TestInlineCallArgumentBindings {

  transparent inline def id(g: Int => Int): Int => Int = g

  transparent inline def id2(g: (Int, Int) => Int): (Int, Int) => Int = g

  transparent inline def mkA(k: Int, g: Int => Int): Int => Int = x => g(x) + k

  transparent inline def twice(x: Int): Int = x + x

  // `mkNext` and `mkLogged` return the result of another inline call (a lambda, which refers to a binding with effects)
  var inlineCount = 0

  var inlineLog = ""

  def nextInlineCount(): Int = { inlineCount += 1; inlineCount }

  def inlineLogged(x: Int): Int = { inlineLog += s"s$x;"; x }

  def inlineLoggedF(x: Int): Future[Int] = { inlineLog += s"f$x;"; Future.successful(x) }

  transparent inline def mkNext(g: Int => Int): Int => Int = mkA(nextInlineCount(), g)

  transparent inline def mkLogged(g: Int => Int): Int => Int = mkA(inlineLogged(1), g)

  inline def usesCompilerPlugin: Boolean =
    scala.compiletime.summonFrom {
      case given cps.macros.flags.UseCompilerPlugin.type => true
      case _                                             => false
    }

  class Ops {
    def ap(g: Int => Int, x: Int): Int = g(x)
    def ap_async[F[_]](m: CpsMonad[F], g: Int => F[Int], x: Int): F[Int] = g(x)
  }

}

class TestInlineCallArgumentBindings {

  import TestInlineCallArgumentBindings.*

  var n = 0

  var log = ""

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  def next(): Int = { n += 1; n }

  def logged(x: Int): Int = { log += s"s$x;"; x }

  def loggedF(x: Int): Future[Int] = { log += s"f$x;"; Future.successful(x) }

  @Test def testAsyncLambdaProxy() = {
    val c = async[Future] {
      val r = List(1, 2).map(id((y: Int) => await(f(y, 1))))
      assert(r == List(2, 3), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testInlineCallReturningAsyncLambdaEvaluatedOnce() = {
    val c = async[Future] {
      n = 0
      val r = List(1, 2).map(mkA(next(), y => await(f(y, 10))))
      assert(r == List(12, 13), s"r=$r")
      assert(n == 1, s"n=$n")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncLambdaProxyInSecondArgumentList() = {
    val c = async[Future] {
      val r = List(1, 2).foldLeft(await(f(10, 0)))(id2((acc, y) => acc + await(f(y, 1))))
      assert(r == 15, s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testAsyncLambdaProxyWithAsyncQualifier() = {
    val c = async[Future] {
      val r = Option(await(f(1, 0))).map(id(y => await(f(y, 1))))
      assert(r == Some(2), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testBindingsBeforeLaterAsyncArgument() = {
    val ops = Ops()
    val c = async[Future] {
      log = ""
      val r = ops.ap(mkA(logged(1), y => await(f(y, 10))), await(loggedF(2)))
      assert(r == 13, s"r=$r")
      // the compiler plugin evaluates the binding after the async argument (#225)
      if (!usesCompilerPlugin) then assert(log == "s1;f2;", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testNestedInlineCallReturningAsyncLambda() = {
    val c = async[Future] {
      inlineCount = 0
      val r = List(1, 2).map(mkNext(y => await(f(y, 1))))
      assert(r == List(3, 4), s"r=$r")
      assert(inlineCount == 1, s"inlineCount=$inlineCount")
    }
    FutureCompleter(c)
  }

  @Test def testNestedInlineCallBeforeLaterAsyncArgument() = {
    val ops = Ops()
    val c = async[Future] {
      inlineLog = ""
      val r = ops.ap(mkLogged(y => await(f(y, 10))), await(inlineLoggedF(2)))
      assert(r == 13, s"r=$r")
      // the compiler plugin evaluates the binding after the async argument (#225)
      if (!usesCompilerPlugin) then assert(inlineLog == "s1;f2;", s"inlineLog=$inlineLog")
    }
    FutureCompleter(c)
  }

  @Test def testByNameArgumentWithAsyncBinding() = {
    val c = async[Future] {
      log = ""
      val r = (None: Option[Int]).getOrElse(twice(logged(await(f(1, 0)))))
      assert(r == 2, s"r=$r")
      assert(log == "s1;", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testByNameArgumentWithAsyncBindingNotEvaluated() = {
    val c = async[Future] {
      log = ""
      val r = (Some(5): Option[Int]).getOrElse(twice(logged(await(loggedF(1)))))
      assert(r == 5, s"r=$r")
      assert(log == "", s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testVarargsBeforeLaterAsyncArgument() = {
    val c = async[Future] {
      log = ""
      val r = List(twice(logged(1)), await(loggedF(2)))
      assert(r == List(2, 2), s"r=$r")
      assert(log == "s1;f2;", s"log=$log")
    }
    FutureCompleter(c)
  }

}
