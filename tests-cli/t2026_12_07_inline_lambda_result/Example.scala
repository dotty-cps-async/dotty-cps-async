//> using scala 3.9.0
//> using dep io.github.dotty-cps-async::dotty-cps-async:1.4.1-SNAPSHOT
//> using options -Xcheck-macros
// see: https://github.com/dotty-cps-async/dotty-cps-async/issues/191
// An `await` in an argument of an inline call, which returns a lambda, passed to a parameter of a `transparent inline`
// method. The trees are checked with -Ycheck:all (added by cc.TestsCli): in the plugin, the transformed right part of an
// async proxy was left in the proxy as the owner, also when it was moved into the source of `map` (a closure in the right
// part had a parameter of a lambda as the owner); a branch of `if`, which is an inline call returning a lambda, next to a
// lambda (a type mismatch in the plugin). Runtime behaviour: shared/src/test/scala/cps/TestInlineCallReturningLambda.

import cps.*
import cps.monads.given
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

transparent inline def mk(k: Int): Int => Int = x => x + k
transparent inline def byVal(h: Int => Int): Int = h(3)
transparent inline def byName(h: => Int => Int): Int = h(3)
transparent inline def passOn(h: Int => Int): List[Int] = List(1, 2).map(h)
transparent inline def twice(x: Int): Int = x + x

var counter = 0
def next(): Int = { counter += 1; counter }

@main def test(): Unit =
  val c = async[Future] {
    val r1 = byVal(mk(await(f(1, 2))))
    val r2 = byName(mk(await(f(1, 2))))
    val r3 = passOn(mk(await(f(1, 2))))
    val r4 = twice(await(f(1, 2)) + List(1).map(x => x + 1).sum)
    val h = if (r1 == 6) mk(next()) else (y: Int) => y
    val r5 = h(3)
    List(r1, r2, r3, r4, r5)
  }
  println(Await.result(c, 10.seconds))
