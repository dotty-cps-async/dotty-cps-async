package cpstest

import scala.annotation.experimental
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.monads.{*, given}

given cps.macros.flags.UseCompilerPlugin.type = cps.macros.flags.UseCompilerPlugin

/** Local direct-style methods (https://github.com/dotty-cps-async/dotty-cps-async/issues/175). A local method gets a new
  * symbol when it is copied: inside a lambda or an async block, which the plugin rebuilds, and inside an inline lambda
  * argument (by the Inlining phase).
  */
@experimental
object Test27m1 {

  def f(a: Int, b: Int): Future[Int] = Future(a + b)

  // inside a lambda
  def inLambda(xs: List[Int])(using CpsDirect[Future]): List[Int] =
    xs.map { (n: Int) =>
      def g(using CpsDirect[Future]): Int = await(f(n, 1))
      g + n
    }

  // outside a lambda
  def outsideLambda(n: Int)(using CpsDirect[Future]): Int =
    def g(using CpsDirect[Future]): Int = await(f(n, 1))
    g + n

  // defined outside a lambda, called inside it
  def calledInLambda(xs: List[Int])(using CpsDirect[Future]): List[Int] =
    def g(k: Int)(using CpsDirect[Future]): Int = await(f(k, 1))
    xs.map(x => g(x) * 10)

  // nested, with a type parameter
  def nested(n: Int)(using CpsDirect[Future]): Int =
    def g(using CpsDirect[Future]): Int =
      def h[A](a: A)(using CpsDirect[Future]): A = { await(f(0, 0)); a }
      h(await(f(n, 2)))
    g + g

  // a context function result
  def ctxFun(n: Int)(using CpsDirect[Future]): Int =
    def g: CpsDirect[Future] ?=> Int = await(f(n, 3))
    g

  // a context function result, inside a lambda (copied, as the local method of `inLambda`)
  def ctxFunInLambda(xs: List[Int])(using CpsDirect[Future]): List[Int] =
    xs.map { (n: Int) =>
      def g(k: Int): CpsDirect[Future] ?=> Int = await(f(n, k))
      g(1) + n
    }

  // recursive
  def recursive(n: Int)(using CpsDirect[Future]): Int =
    def loop(i: Int, acc: Int)(using CpsDirect[Future]): Int =
      if (i == 0) acc else loop(i - 1, acc + await(f(i, 0)))
    loop(n, 0)

  inline def twice(inline h: Int => Int): Int = h(1) + h(2)

  def h(n: Int)(using CpsDirect[Future]): Int = await(f(n, 1))

  // inside an inline lambda argument (copied by the Inlining phase, before the cps phase)
  def inInlineArg(using CpsDirect[Future]): Int =
    twice { x =>
      def g(using CpsDirect[Future]): Int = await(f(x, 1))
      def g1(using CpsDirect[Future]): Int = h(x)
      g + g1
    }

  def main(args: Array[String]): Unit = {
    val n = 5
    val r = async[Future] {
      // inside an async block
      def g(using CpsDirect[Future]): Int = await(f(n, 1))
      // a context function result, inside an async block
      def g1: CpsDirect[Future] ?=> Int = await(f(n, 3))
      List(
        inLambda(List(1, 10)),
        outsideLambda(1),
        calledInLambda(List(1, 2)),
        nested(1),
        ctxFun(1),
        ctxFunInLambda(List(1, 10)),
        recursive(4),
        inInlineArg,
        g + n,
        g1 + n
      )
    }
    println(Await.result(r, 5.seconds))
  }

}
