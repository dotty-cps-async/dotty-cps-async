package cpstest

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.testconfig.given
import cps.monads.given
import cps.util.FutureCompleter

/** A try whose value is an async lambda, as an argument: the try with its catch cases and the (sync) finalizer is evaluated
  * once, when the lambda is created. (The macro reports an async lambda as the value of a try as not supported; with an async
  * finalizer the plugin reports it too, see cc.Test16Neg.) See https://github.com/dotty-cps-async/dotty-cps-async/issues/199
  */
class TestTryWithAsyncLambdaResult {

  def g(x: Int): Future[Int] = Future.successful(x)

  def mayFail(doFail: Boolean): Unit = if doFail then throw new RuntimeException("in try")

  @Test def testCatchAndSyncFinalizer() = {
    var log = List.empty[String]
    val c = async[Future] {
      val r = List(false, true).map { doFail =>
        List(1, 2).map(
          try {
            mayFail(doFail)
            (x: Int) => x + await(g(1))
          } catch {
            case e: RuntimeException => (x: Int) => x + await(g(100))
          } finally {
            log = s"finally($doFail)" :: log
          }
        )
      }
      assert(r == List(List(2, 3), List(101, 102)), s"r=$r")
      assert(log.reverse == List("finally(false)", "finally(true)"), s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testCatchWithoutFinalizer() = {
    val c = async[Future] {
      val r = List(false, true).map { doFail =>
        List(1, 2).map(
          try {
            mayFail(doFail)
            (x: Int) => x + await(g(1))
          } catch {
            case e: RuntimeException => (x: Int) => x + await(g(100))
          }
        )
      }
      assert(r == List(List(2, 3), List(101, 102)), s"r=$r")
    }
    FutureCompleter(c)
  }

  @Test def testSyncFinalizerWithoutCatch() = {
    var log = List.empty[String]
    val c = async[Future] {
      val r = List(1, 2).map(
        try {
          mayFail(false)
          (x: Int) => x + await(g(1))
        } finally {
          log = "finally" :: log
        }
      )
      assert(r == List(2, 3), s"r=$r")
      assert(log == List("finally"), s"log=$log")
    }
    FutureCompleter(c)
  }

  @Test def testSyncFinalizerWithoutCatchException() = {
    var log = List.empty[String]
    val c = async[Future] {
      val r =
        try
          List(1, 2).map(
            try {
              mayFail(true)
              (x: Int) => x + await(g(1))
            } finally {
              log = "finally" :: log
            }
          )
        catch case e: RuntimeException => List(-1)
      assert(r == List(-1), s"r=$r")
      assert(log == List("finally"), s"log=$log")
    }
    FutureCompleter(c)
  }

}
