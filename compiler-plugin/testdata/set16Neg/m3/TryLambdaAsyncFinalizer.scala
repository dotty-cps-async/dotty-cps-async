package cpstest

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.monads.given

given cps.macros.flags.UseCompilerPlugin.type = cps.macros.flags.UseCompilerPlugin

// https://github.com/dotty-cps-async/dotty-cps-async/issues/199
class TryLambdaAsyncFinalizerM3 {

  var log = List.empty[String]

  def shouldNotCompile(): Future[List[Int]] = async[Future] {
    List(1, 2).map(
      try {
        (x: Int) => x + await(Future.successful(1))
      } catch {
        case e: RuntimeException => (x: Int) => x + await(Future.successful(100))
      } finally {
        await(Future.successful { log = "finally" :: log })
      }
    )
  }

}
