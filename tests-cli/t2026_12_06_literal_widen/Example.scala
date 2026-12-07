//> using scala 3.9.0
//> using dep io.github.dotty-cps-async::dotty-cps-async:1.4.1-SNAPSHOT
//> using options -Xcheck-macros
// see: https://github.com/dotty-cps-async/dotty-cps-async/issues/167
// Async values with a literal or a singleton type. The trees are checked with -Ycheck:all (added by cc.TestsCli):
//  - a value, which is bound to a val, assigned to a var, passed as an argument or returned from `async`, where the declared
//    type requires the literal or singleton type (`"a" | "b"`, `a.type`, `this.type`): the plugin widened the value type (the
//    type argument of `map`, the type of the temporary val of an assignment) to `String`;
//  - `if` / `match` with literal branches (an inferred union `1 | 2`): the plugin built the monadic tree with `Int`, but
//    bound it as `1 | 2`.
// `CompletableFuture` is an invariant monad: `F[String]` does not conform to `F["a" | "b"]`.
// Also a value of a function type (`F[Int => Int]`, not a shifted lambda). (Plugin only: direct-style functions, a selection
// with a singleton type of a term from an awaited value, #179 in the macro: compiler-plugin/testdata/set26literalWiden.)

import cps.*
import cps.monads.{*, given}
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global
import java.util.concurrent.CompletableFuture

class Holder(val name: String)

class Cell:
  var s: "a" | "b" = "a"

class Node:
  def checkVal(): Future[Boolean] = async[Future] {
    val me: this.type = await(Future.successful[this.type](this))
    me eq this
  }
  def checkVar(): Future[Boolean] = async[Future] {
    var me: this.type = this
    me = await(Future.successful[this.type](this))
    me eq this
  }

def pick(s: "a" | "b"): Boolean = s == "b"

@main def test(): Unit =
  val a = Holder("a")
  val cell = Cell()
  def run[T](f: Future[T]): T = Await.result(f, 5.seconds)
  def runCF[T](f: CompletableFuture[T]): T = f.get()
  def cf[T](x: T): CompletableFuture[T] = CompletableFuture.completedFuture(x)

  val c1 = async[Future] {
    val s: "a" | "b" = await(Future.successful["b"]("b"))
    s == "b"
  }
  assert(run(c1), "c1")

  val c2 = async[Future] {
    var s: "a" | "b" = "a"
    s = await(Future.successful["b"]("b"))
    s == "b"
  }
  assert(run(c2), "c2")

  val c3 = async[Future] {
    var s: "a" | "b" = await(Future.successful["b"]("b"))
    val r = s == "b"
    s = "a"
    r && s == "a"
  }
  assert(run(c3), "c3")

  val c4 = async[Future] {
    cell.s = await(Future.successful["b"]("b"))
    cell.s == "b"
  }
  assert(run(c4), "c4")

  val c5 = async[Future] {
    await(Future.successful(cell)).s = await(Future.successful["a"]("a"))
    cell.s == "a"
  }
  assert(run(c5), "c5")

  val c6 = async[Future] {
    val s: "b" = await(Future.successful["b"]("b"))
    val z: "b" = s
    z == "b"
  }
  assert(run(c6), "c6")

  val c7 = async[Future] {
    var cur: a.type = a
    cur = await(Future.successful[a.type](a))
    cur.name
  }
  assert(run(c7) == "a", "c7")

  val c8 = async[Future] {
    val cur: a.type = await(Future.successful[a.type](a))
    val z: a.type = cur
    z.name
  }
  assert(run(c8) == "a", "c8")

  val c9 = async[Future] {
    val s: "a" | "b" = { await(Future.successful(1)); "b" }
    s == "b"
  }
  assert(run(c9), "c9")

  val c10 = async[Future] {
    var s: "a" | "b" = "a"
    s = { await(Future.successful(1)); "b" }
    s == "b"
  }
  assert(run(c10), "c10")

  val c11 = async[Future] {
    val s: "a" | "b" = if (await(Future.successful(true))) "a" else "b"
    val t: "a" | "b" = await(Future.successful(1)) match { case 1 => "a"; case _ => "b" }
    s == "a" && t == "a"
  }
  assert(run(c11), "c11")

  val c12 = async[Future] {
    val s: Int = if (await(Future.successful(true))) 1 else 2
    val t = if (await(Future.successful(true))) "a" else "b"
    val u: String = await(Future.successful(1)) match { case 1 => "a"; case _ => "b" }
    s == 1 && t == "a" && u == "a"
  }
  assert(run(c12), "c12")

  val c13: Future[String] = async[Future] {
    if (await(Future.successful(true))) "a" else "b"
  }
  assert(run(c13) == "a", "c13")

  val c14: Future["a" | "b"] = async[Future] {
    if (await(Future.successful(true))) "a" else "b"
  }
  assert(run(c14) == "a", "c14")

  val c15 = async[Future] {
    pick(await(Future.successful["b"]("b")))
  }
  assert(run(c15), "c15")

  val c16 = async[Future] {
    val s: Int = try { await(Future.successful(1)); 1 } catch { case e: Exception => 2 }
    val t = try { await(Future.successful(1)); 1 } finally { () }
    s == 1 && t == 1
  }
  assert(run(c16), "c16")

  assert(run(Node().checkVal()), "checkVal")
  assert(run(Node().checkVar()), "checkVar")

  val c17 = async[CompletableFuture] {
    val s: "a" | "b" = { await(cf(1)); "b" }
    val t: Int = if (await(cf(true))) 1 else 2
    s == "b" && t == 1
  }
  assert(runCF(c17), "c17")

  val c18: CompletableFuture[Int] = async[CompletableFuture] {
    if (await(cf(true))) 1 else 2
  }
  assert(runCF(c18) == 1, "c18")

  val c19: CompletableFuture["a" | "b"] = async[CompletableFuture] {
    await(cf(1))
    "b"
  }
  assert(runCF(c19) == "b", "c19")

  val c20 = async[CompletableFuture] {
    var cur: a.type = a
    cur = await(cf[a.type](a))
    cur.name
  }
  assert(runCF(c20) == "a", "c20")

  val c21 = async[Future] {
    val h: Int => Int = _ + 1
    val g = if (await(Future.successful(true))) { await(Future.successful(1)); h } else h
    await(Future.successful(2))
    g
  }
  assert(run(c21)(1) == 2, "c21")

  println("Ok")
