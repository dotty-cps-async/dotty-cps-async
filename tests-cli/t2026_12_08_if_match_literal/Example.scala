//> using scala 3.9.0
//> using dep io.github.dotty-cps-async::dotty-cps-async:1.4.1-SNAPSHOT
//> using options -Xcheck-macros
// see: https://github.com/dotty-cps-async/dotty-cps-async/issues/200
// `if` / `match` with an async branch, whose value is bound to a val, assigned to a var or returned from `async`, where the
// declared type requires the literal types (`"a" | "b"`). The plugin put the branches into the monad with the widened type
// (`F[String]`) before the declared type was known: the trees failed -Ycheck:all (added by cc.TestsCli).
// `CompletableFuture` is an invariant monad: a branch of a narrower type (`throw`, `await` of `F["a"]`) is cast. Also the
// value of an `if` in a case of a `match` of a wider type, and of branches of different types (cast to the type of the match).
// (Plugin only: a direct-style function with such a result, compiler-plugin/testdata/set26literalWiden.)

import cps.*
import cps.monads.{*, given}
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global
import java.util.concurrent.CompletableFuture

class Cell:
  var s: "a" | "b" = "a"

def pick(s: "a" | "b"): Boolean = s == "b"

@main def test(): Unit =
  val cell = Cell()
  val n = 1
  val flag = true
  def run[T](f: Future[T]): T = Await.result(f, 5.seconds)
  def runCF[T](f: CompletableFuture[T]): T = f.get()
  def fut[T](x: T): Future[T] = Future.successful(x)
  def cf[T](x: T): CompletableFuture[T] = CompletableFuture.completedFuture(x)

  val c1 = async[Future] {
    val s: "a" | "b" = if (await(fut(true))) { await(fut(1)); "a" } else "b"
    pick(s)
  }
  assert(!run(c1), "c1")

  val c2 = async[Future] {
    val s: "a" | "b" = if (flag) { await(fut(1)); "a" } else "b"
    val t: "a" | "b" = n match { case 1 => await(fut(1)); "a"; case _ => "b" }
    val u: "a" | "b" = await(fut(2)) match { case 1 => await(fut(1)); "a"; case _ => "b" }
    s == "a" && t == "a" && u == "b"
  }
  assert(run(c2), "c2")

  val c3 = async[Future] {
    var s: "a" | "b" = "a"
    s = if (await(fut(true))) { await(fut(1)); "b" } else "a"
    cell.s = n match { case 1 => await(fut(1)); "b"; case _ => "a" }
    s == "b" && cell.s == "b"
  }
  assert(run(c3), "c3")

  val c4: Future["a" | "b"] = async[Future] {
    if (flag) { await(fut(1)); "a" } else "b"
  }
  assert(run(c4) == "a", "c4")

  val c5 = async[Future] {
    val s: "a" | "b" = if (await(fut(true))) (if (await(fut(false))) { await(fut(1)); "a" } else "b") else "a"
    val t: "a" | "b" = if (await(fut(true))) (await(fut(2)) match { case 1 => await(fut(1)); "a"; case _ => "b" }) else "a"
    val u: "a" | "b" | "c" = n match { case 1 => if (flag) { await(fut(1)); "a" } else "b"; case _ => "c" }
    s == "b" && t == "b" && u == "a"
  }
  assert(run(c5), "c5")

  val c6 = async[Future] {
    val s: "a" | "b" = await(fut(Option(3))) match
      case Some(x) if x > 2 => await(fut(x)); "a"
      case Some(_)          => "b"
      case None             => await(fut(0)); "b"
    s == "a"
  }
  assert(run(c6), "c6")

  val c7 = async[CompletableFuture] {
    val s: "a" | "b" = if (await(cf(true))) { await(cf(1)); "a" } else "b"
    val t: "a" | "b" = await(cf(1)) match { case 1 => await(cf(1)); "a"; case _ => "b" }
    val u: "a" | "b" = n match { case 1 => await(cf(1)); "a"; case _ => "b" }
    val v: 1 | 2 = if (await(cf(true))) { await(cf(0)); 1 } else 2
    val w: "a" | "b" = if (!flag) { await(cf(1)); "a" } else { await(cf(2)); "b" }
    s == "a" && t == "a" && u == "a" && v == 1 && w == "b"
  }
  assert(runCF(c7), "c7")

  val c8: CompletableFuture["a" | "b"] = async[CompletableFuture] {
    if (await(cf(true))) { await(cf(1)); "a" } else "b"
  }
  assert(runCF(c8) == "a", "c8")

  val c9 = async[CompletableFuture] {
    val s: "a" | "b" = if (await(cf(true))) { val x = 1; await(cf(x)); "a" } else "b"
    val t: "a" | "b" | "c" = n match { case 1 => if (flag) { await(cf(1)); "a" } else "b"; case _ => "c" }
    s == "a" && t == "a"
  }
  assert(runCF(c9), "c9")

  val c10 = async[CompletableFuture] {
    val s: Any = n match { case 1 => await(cf(1)); 1; case _ => "b" }
    val t: Any = n match { case 1 => if (flag) { await(cf(1)); 1 } else 2; case _ => "x" }
    s == 1 && t == 1
  }
  assert(runCF(c10), "c10")

  val c11 = async[CompletableFuture] {
    val s: "a" | "b" = if (await(cf(true))) { await(cf(1)); "a" } else throw IllegalStateException("c11")
    val t: "a" | "b" = if (flag) await(cf["a"]("a")) else "b"
    val u: "a" | "b" = if (flag) (if (await(cf(true))) { await(cf(1)); "a" } else throw IllegalStateException("c11")) else "b"
    s == "a" && t == "a" && u == "a"
  }
  assert(runCF(c11), "c11")

  println("Ok")
