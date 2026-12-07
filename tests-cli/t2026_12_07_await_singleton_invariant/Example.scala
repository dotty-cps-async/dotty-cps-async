//> using scala 3.9.0
//> using dep io.github.dotty-cps-async::dotty-cps-async:1.4.1-SNAPSHOT
//> using options -Xcheck-macros
// see: https://github.com/dotty-cps-async/dotty-cps-async/issues/201
// `await` of `F[a.type]` (also `F[a.type | b.type]`, `F[1]`) with an invariant monad (`CompletableFuture`), where the value
// is used with the widened type: `F[a.type]` does not conform to `F[Holder]`.
//  - macro: the expansion crashed with `ExprCastException` (or built an ill-typed `map` / `flatMap`);
//  - plugin: `map[Holder, ..]` was applied to `F[a.type]`: the trees failed -Ycheck:all (added by cc.TestsCli).

import cps.*
import cps.monads.{*, given}
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global
import java.util.concurrent.CompletableFuture

class Holder(val name: String)

class Box[T](val fa: CompletableFuture[T])

class Node:
  def me: CompletableFuture[this.type] = cf[this.type](this)
  def check(): CompletableFuture[Boolean] = async[CompletableFuture] {
    val x = await(me)
    x eq this
  }

def cf[T](t: T): CompletableFuture[T] = CompletableFuture.completedFuture[T](t)

def nm(h: Holder): String = h.name

def generic[F[_]: CpsMonad](h: Holder)(fa: F[h.type]): F[String] = async[F] {
  val x = await(fa)
  x.name
}

@main def test(): Unit =
  val a = Holder("a")
  val b = Holder("b")

  // the example of the issue: bound to a val with an inferred type
  val c1 = async[CompletableFuture] {
    val x = await(cf[a.type](a))
    x.name
  }
  assert(c1.get() == "a", "c1")

  val c2 = async[CompletableFuture] {
    await(cf[a.type](a)).name
  }
  assert(c2.get() == "a", "c2")

  // the awaited tree is async
  val c3 = async[CompletableFuture] {
    val x = await(await(cf[CompletableFuture[a.type]](cf[a.type](a))))
    x.name
  }
  assert(c3.get() == "a", "c3")

  val c4 = async[CompletableFuture] {
    val x = await({ val u = await(cf(1)); cf[a.type](a) })
    x.name
  }
  assert(c4.get() == "a", "c4")

  val c5 = async[CompletableFuture] {
    nm(await(cf[a.type](a)))
  }
  assert(c5.get() == "a", "c5")

  // the singleton type is required: no widening
  val c6 = async[CompletableFuture] {
    val x: a.type = await(cf[a.type](a))
    x.name
  }
  assert(c6.get() == "a", "c6")

  val c7 = async[CompletableFuture] {
    val x = await(cf[a.type | b.type](b))
    x.name
  }
  assert(c7.get() == "b", "c7")

  // the other monad is invariant: the conversion is applied to CompletableFuture[a.type]
  val c8 = async[Future] {
    val x = await(cf[a.type](a))
    x.name
  }
  assert(Await.result(c8, 5.seconds) == "a", "c8")

  val c9 = async[CompletableFuture] {
    var v: Holder = b
    v = await(cf[a.type](a))
    v.name
  }
  assert(c9.get() == "a", "c9")

  val c10 = async[CompletableFuture] {
    if (await(cf[a.type](a)) eq a) "a" else "x"
  }
  assert(c10.get() == "a", "c10")

  val c11 = async[CompletableFuture] {
    val x = await(cf[1](1))
    x + await(cf["a"]("a")).length
  }
  assert(c11.get() == 2, "c11")

  val c12 = async[CompletableFuture] {
    List(1, 2).map(i => await(cf[a.type](a)).name + i)
  }
  assert(c12.get() == List("a1", "a2"), "c12")

  val c13 = async[CompletableFuture] {
    await(cf[a.type](a)) match
      case h: Holder => h.name
  }
  assert(c13.get() == "a", "c13")

  val c14 = async[CompletableFuture] {
    val x = await(cf[a.type](a))
    val y = await(cf[b.type](b))
    x.name + y.name
  }
  assert(c14.get() == "ab", "c14")

  val c15 = async[CompletableFuture] {
    val x = a.name match
      case "a" => await(cf[a.type](a))
      case _   => b
    x.name
  }
  assert(c15.get() == "a", "c15")

  val c16 = async[CompletableFuture] {
    val x =
      try await(cf[a.type](a))
      catch { case ex: RuntimeException => b }
    x.name
  }
  assert(c16.get() == "a", "c16")

  val c17 = async[CompletableFuture] {
    val x = (await(cf[a.type](a)): Holder)
    x.name
  }
  assert(c17.get() == "a", "c17")

  // the awaited tree is a selection
  val box = Box(cf[a.type](a))
  val c18 = async[CompletableFuture] {
    val x = await(box.fa)
    x.name
  }
  assert(c18.get() == "a", "c18")

  val c19 = async[CompletableFuture] {
    (await(cf[a.type](a)), await(cf[b.type](b)))
  }
  assert(c19.get()._2.name == "b", "c19")

  val c20 = async[CompletableFuture] {
    var i = 0
    var s = ""
    while (i < 2) {
      s = s + await(cf[a.type](a)).name
      i += 1
    }
    s
  }
  assert(c20.get() == "aa", "c20")

  val c21 = async[CompletableFuture] {
    await(cf[a.type](a))
    1
  }
  assert(c21.get() == 1, "c21")

  assert(generic[CompletableFuture](a)(cf[a.type](a)).get() == "a", "generic")

  assert(Node().check().get(), "this.type")

  println("Ok")
