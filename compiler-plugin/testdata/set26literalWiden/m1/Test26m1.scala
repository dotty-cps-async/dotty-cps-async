package cpstest

import scala.annotation.experimental
import java.util.concurrent.CompletableFuture
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.*
import cps.monads.{*, given}

given cps.macros.flags.UseCompilerPlugin.type = cps.macros.flags.UseCompilerPlugin

/** Literal and singleton types of async values, which are required by the declared type, with the invariant monad
  * `CompletableFuture` (https://github.com/dotty-cps-async/dotty-cps-async/issues/167):
  *   - direct-style functions: the transformed body is `F` of the result type;
  *   - a selection with a singleton type of a term from an awaited value (not supported by the macro, #179), with `Future`.
  */
@experimental
class Node26 {

  def self(using CpsDirect[CompletableFuture]): this.type = {
    await(CompletableFuture.completedFuture(1))
    this
  }

}

class Holder26(val name: String) {
  def self: this.type = this
}

@experimental
object Test26m1 {

  def ab(c: Boolean)(using CpsDirect[CompletableFuture]): "a" | "b" =
    if (await(CompletableFuture.completedFuture(c))) "a" else "b"

  def b()(using CpsDirect[CompletableFuture]): "a" | "b" = {
    await(CompletableFuture.completedFuture(1))
    "b"
  }

  def n(c: Boolean)(using CpsDirect[CompletableFuture]): Int =
    if (await(CompletableFuture.completedFuture(c))) 1 else 2

  def main(args: Array[String]): Unit = {
    val node = Node26()
    val h = Holder26("h")
    val r = async[CompletableFuture] {
      List(ab(true), ab(false), b(), n(true), n(false), node.self eq node)
    }
    val f = async[Future] {
      val z: h.type = await[Future, h.type, Future](Future.successful[h.type](h)).self
      z.name
    }
    println(r.get() :+ Await.result(f, 5.seconds))
  }

}
