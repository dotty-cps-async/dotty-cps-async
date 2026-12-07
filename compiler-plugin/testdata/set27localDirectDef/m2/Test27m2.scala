package cpstest

import scala.annotation.experimental
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.monads.{*, given}

import cpstest.lib27.Lib27

given cps.macros.flags.UseCompilerPlugin.type = cps.macros.flags.UseCompilerPlugin

/** Direct-style methods of another compilation unit (`lib`): a method with a context function result had the type of the
  * method without the plugin (`Cannot emit primitive conversion from I to Ljava/lang/Object;` in the backend).
  */
@experimental
object Test27m2 {

  def direct(n: Int)(using CpsDirect[Future]): Int =
    Lib27.ctxFun(n) + Lib27.direct(n)

  def main(args: Array[String]): Unit = {
    val r = async[Future] {
      List(direct(1), Lib27.ctxFun(10))
    }
    println(Await.result(r, 5.seconds))
  }

}
