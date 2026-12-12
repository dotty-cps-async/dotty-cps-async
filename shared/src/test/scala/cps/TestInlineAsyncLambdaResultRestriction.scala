package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given

/** An async lambda, which is the result of an inline call, bound to a variable, cast or applied, is reported as not supported, at
  * the inline call (restriction, https://github.com/dotty-cps-async/dotty-cps-async/issues/192).
  */
object TestInlineAsyncLambdaResultRestriction {

  transparent inline def anyValue(x: Any): Any = x

  transparent inline def anyByName(x: => Any): Any = x

  transparent inline def id(g: Int => Int): Int => Int = g

  transparent inline def mkA(k: Int, g: Int => Int): Int => Int = x => g(x) + k

  transparent inline def applyTo(x: Int, g: Int => Int): Int = g(x)

  class Obj(k: Int) {
    transparent inline def mkA(g: Int => Int): Int => Int = x => g(x) + k
  }

  def f(a: Int, b: Int): Future[Int] = Future.successful(a + b)

  def getObj(k: Int): Future[Obj] = Future.successful(Obj(k))

  inline def usesCompilerPlugin: Boolean =
    scala.compiletime.summonFrom {
      case given cps.macros.flags.UseCompilerPlugin.type => true
      case _                                             => false
    }

  /** The macro reports the restriction (also with the runtime await: the lambda in an inline proxy is shifted); the compiler plugin
    * transforms `async` after the typer: there are no errors here.
    */
  inline def checkErrors(errors: List[scala.compiletime.testing.Error], expected: String): Unit =
    val messages = errors.map(_.message).mkString("\n")
    if (usesCompilerPlugin) then assert(errors.isEmpty, messages)
    else
      assert(
        errors.exists(_.message.contains("async lambda, which is the result of an inline call, can't be " + expected)),
        messages
      )
      assert(!errors.exists(_.message.contains("Exception occurred while executing macro expansion")), messages)

}

class TestInlineAsyncLambdaResultRestriction {

  import TestInlineAsyncLambdaResultRestriction.*

  @Test def testCastOfValueParameter(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        val r = anyValue((y: Int) => await(f(y, 1))).asInstanceOf[Int => Int]
        r(2)
      }
    """)
    checkErrors(errors, "a qualifier of a selection (asInstanceOf)")
  }

  @Test def testCastOfByNameParameter(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        val r = anyByName((y: Int) => await(f(y, 1))).asInstanceOf[Int => Int]
        r(2)
      }
    """)
    checkErrors(errors, "a qualifier of a selection (asInstanceOf)")
  }

  @Test def testBoundToVal(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        val r = id((y: Int) => await(f(y, 1)))
        r(2)
      }
    """)
    checkErrors(errors, "a result of expression")
  }

  @Test def testApplied(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        id((y: Int) => await(f(y, 1)))(2)
      }
    """)
    checkErrors(errors, "a qualifier of a selection (apply)")
  }

  // the call has an async argument: the lambda would be built after its await, as a value in the monad (#229)
  @Test def testAfterAsyncArgumentPassedToMethod(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        List(1, 2).map(mkA(await(f(1, 0)), y => y + await(f(y, 1))))
      }
    """)
    checkErrors(errors, "built after an async argument or receiver of the call is awaited")
  }

  @Test def testAfterAsyncArgumentPassedToInlineMethod(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        applyTo(1, mkA(await(f(1, 0)), y => y + await(f(y, 1))))
      }
    """)
    checkErrors(errors, "built after an async argument or receiver of the call is awaited")
  }

  @Test def testAfterAsyncReceiver(): Unit = {
    val errors = scala.compiletime.testing.typeCheckErrors("""
      async[Future] {
        List(1, 2).map(await(getObj(1)).mkA(y => y + await(f(y, 1))))
      }
    """)
    checkErrors(errors, "built after an async argument or receiver of the call is awaited")
  }

}
