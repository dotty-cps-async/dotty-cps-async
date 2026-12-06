//> using scala 3.9.0
//> using dep io.github.dotty-cps-async::dotty-cps-async:1.4.1-SNAPSHOT
//> using options -Xcheck-macros
// see: https://github.com/dotty-cps-async/dotty-cps-async/issues/183
// A spliced sequence argument `xs*`, which is bound to a val before the call (it is async, or it is not a pure path in a call
// with an async argument): the val has the type of the sequence, the call gets `a0*`. The trees are checked with -Ycheck:all
// (added by cc.TestsCli): the val had the repeated type, which elimRepeated turned into `Seq[Int]` with a parameter `Int`.

import cps.*
import cps.monads.given
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

def all(xs: Int*): Seq[Int] = xs
def curried(xs: Int*)(b: Int): (Seq[Int], Int) = (xs, b)
def after(a: Int, xs: Int*): (Int, Seq[Int]) = (a, xs)

@main def test(): Unit =
  var log = List.empty[String]
  def first(): Seq[Int] = { log = "first" :: log; Seq(1, 2) }
  val c1 = async[Future] {
    all(await(Future.successful(Seq(1, 2)))*)
  }
  val r1 = Await.result(c1, 5.seconds)
  assert(r1 == Seq(1, 2), s"r1=$r1")
  val c2 = async[Future] {
    curried(first()*)(await(Future.successful { log = "await" :: log; 0 }))
  }
  val r2 = Await.result(c2, 5.seconds)
  assert(r2 == (Seq(1, 2), 0), s"r2=$r2")
  assert(log.reverse == List("first", "await"), s"log=$log")
  val c3 = async[Future] {
    after(await(Future.successful(0)), first()*)
  }
  val r3 = Await.result(c3, 5.seconds)
  assert(r3 == (0, Seq(1, 2)), s"r3=$r3")
  val xs = Seq(3, 4)
  val c4 = async[Future] {
    after(await(Future.successful(0)), xs*)
  }
  val r4 = Await.result(c4, 5.seconds)
  assert(r4 == (0, Seq(3, 4)), s"r4=$r4")
  println("Ok")
