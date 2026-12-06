package cps

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import org.junit.{Test, Ignore}
import org.junit.Assert.*

import cps.monads.{*, given}
import cps.testconfig.given
import cps.util.FutureCompleter

// https://github.com/dotty-cps-async/dotty-cps-async/issues/183
class TestSplicedSeqArg {

  def all(xs: Int*): Seq[Int] = xs
  def curried(xs: Int*)(b: Int): (Seq[Int], Int) = (xs, b)
  def after(a: Int, xs: Int*): (Int, Seq[Int]) = (a, xs)

  @Test def testAsyncSplicedSeq() = {
    val c = async[Future] {
      all(await(Future.successful(Seq(1, 2)))*)
    }
    FutureCompleter(c.map(v => assert(v == Seq(1, 2), s"v=$v")))
  }

  @Test def testSyncSplicedSeqBeforeAsyncArg() = {
    var log = List.empty[String]
    def first(): Seq[Int] = { log = "first" :: log; Seq(1, 2) }
    val c = async[Future] {
      curried(first()*)(await(Future.successful { log = "await" :: log; 0 }))
    }
    FutureCompleter(c.map { v =>
      assert(v == (Seq(1, 2), 0), s"v=$v")
      assert(log.reverse == List("first", "await"), s"log=$log")
    })
  }

  @Test def testSplicedSeqAfterAsyncArg() = {
    def first(): Seq[Int] = Seq(1, 2)
    val xs = Seq(3, 4)
    val c = async[Future] {
      val a = after(await(Future.successful(0)), first()*)
      val b = after(await(Future.successful(1)), xs*)
      val d = after(await(Future.successful(2)), await(Future.successful(Seq(5)))*)
      (a, b, d)
    }
    FutureCompleter(c.map(v => assert(v == ((0, Seq(1, 2)), (1, Seq(3, 4)), (2, Seq(5))), s"v=$v")))
  }

  @Test def testAsyncSplicedSeqInGenericMonad() = {
    def run[F[_]: CpsMonad](r: () => F[Seq[Int]]): F[Seq[Int]] = async[F] {
      all(await(r())*)
    }
    FutureCompleter(run[Future](() => Future.successful(Seq(7))).map(v => assert(v == Seq(7), s"v=$v")))
  }

  def hv(xs: ("a" | "b")*): String = xs.mkString

  // an async sequence with a literal element type (was left in #186)
  @Test def testAsyncSplicedSeqOfLiteralsInGenericMonad() = {
    def run[F[_]: CpsMonad](r: () => F[Int]): F[String] = async[F] {
      hv((if (await(r()) > 0) List("a") else List("b"))*)
    }
    FutureCompleter(run[Future](() => Future.successful(1)).map(v => assert(v == "a", s"v=$v")))
  }

}
