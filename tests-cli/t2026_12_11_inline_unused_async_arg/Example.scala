//> using scala 3.9.0
//> using dep io.github.dotty-cps-async::dotty-cps-async:1.4.1-SNAPSHOT
//> using options -Wunused:all -Werror
// see: https://github.com/dotty-cps-async/dotty-cps-async/issues/229
// An async argument of an inline call is awaited before the next arguments are evaluated. When the inlined body does not
// use the argument, it is awaited without a val: its value is passed to a lambda with a given parameter, so -Wunused does
// not warn ("unused local definition" / "unused explicit parameter").

import cps.*
import cps.monads.{*, given}
import scala.annotation.unused
import scala.concurrent.*
import scala.concurrent.duration.*
import scala.concurrent.ExecutionContext.Implicits.global

transparent inline def ignore(@unused x: Int): Int = 1

transparent inline def second(@unused x: Int, y: Int): Int = y

def f(x: Int): Future[Int] = Future.successful(x)

def g2(a: Int, b: Int): Int = a * 10 + b

@main def test(): Unit =
  val f1 = async[Future] { ignore(await(f(1))) }
  val f2 = async[Future] { second(await(f(1)), 2) }
  val f3 = async[Future] {
    val r = second(await(f(1)), 3)
    r
  }
  val f4 = async[Future] { g2(second(await(f(1)), 4), 1) }
  // a used and an unused async argument
  val f5 = async[Future] { second(await(f(1)), await(f(5))) }
  val r = Await.result(Future.sequence(List(f1, f2, f3, f4, f5)), 5.seconds)
  println(r)
  assert(r == List(1, 2, 3, 41, 5))
