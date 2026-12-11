package cpstest

import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.monads.{ *, given }

// a call of a @makeCPS method, deferred by the macro to the plugin, with an argument, which is the call of an inline method
//  returning an async lambda: the plugin gets the inline call with its bindings, which are evaluated after the earlier async
//  argument (#216)
class Test12m6Holder {
  @cps.plugin.annotation.makeCPS
  def m(a: Int, f: Int => Int): Int = f(a)
}

object Test12m6 {

  var log = List.empty[String]

  val holder = new Test12m6Holder

  transparent inline def id(g: Int => Int): Int => Int = g

  transparent inline def mkA(k: Int, g: Int => Int): Int => Int = x => g(x) + k

  def logged(x: Int): Int = { log = log :+ s"k$x"; x }

  def main(args: Array[String]): Unit = {
    val fr1 = async[Future] {
      holder.m(1, id(x => x + await(Future.successful(2))))
    }
    val r1 = Await.result(fr1, 1000.millis)
    log = Nil
    val fr2 = async[Future] {
      holder.m(await({ log = log :+ "arg"; Future.successful(1) }), mkA(logged(10), x => x + await(Future.successful(2))))
    }
    val r2 = Await.result(fr2, 1000.millis)
    println(s"$r1 $r2 ${log.mkString(",")}")
  }
}
