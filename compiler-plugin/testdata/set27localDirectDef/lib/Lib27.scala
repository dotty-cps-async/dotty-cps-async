package cpstest.lib27

import scala.annotation.experimental
import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.monads.{*, given}

/** Direct-style methods, called from another compilation unit (`m2`). */
@experimental
object Lib27 {

  // a context function result: the monad type is taken from the `CpsTransformed` annotation
  def ctxFun(n: Int): CpsDirect[Future] ?=> Int = await(Future(n + 1))

  def direct(n: Int)(using CpsDirect[Future]): Int = await(Future(n + 2))

}
