package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.pe.{PureEffect, given}
import cps.util.FutureCompleter

/** `await` of `F[a.type]` with an invariant monad (`PureEffect`), where the value is used with the widened type: `F[a.type]` does
  * not conform to `F[Holder]` (https://github.com/dotty-cps-async/dotty-cps-async/issues/201).
  */
class TestAwaitSingletonInvariant {

  import TestAwaitSingletonInvariant.*

  val a = Holder("a")
  val b = Holder("b")

  def check[T](c: PureEffect[T])(p: T => Boolean) =
    FutureCompleter(c.unsafeRunFuture().map(x => assert(p(x), s"x=$x")))

  @Test def testBoundToVal() = {
    val c = async[PureEffect] {
      val x = await(PureEffect.pure[a.type](a))
      x.name
    }
    check(c)(_ == "a")
  }

  @Test def testSelect() = {
    val c = async[PureEffect] {
      await(PureEffect.pure[a.type](a)).name
    }
    check(c)(_ == "a")
  }

  @Test def testResult() = {
    val c: PureEffect[Holder] = async[PureEffect] {
      await(PureEffect.pure[a.type](a))
    }
    check(c)(_ eq a)
  }

  @Test def testSingletonResult() = {
    val c: PureEffect[a.type] = async[PureEffect] {
      await(PureEffect.pure[a.type](a))
    }
    check(c)(_ eq a)
  }

  @Test def testTail() = {
    val c: PureEffect[Holder] = async[PureEffect] {
      val u = await(PureEffect.pure(1))
      await(PureEffect.pure[a.type](a))
    }
    check(c)(_ eq a)
  }

  @Test def testAwaitOfAsync() = {
    val c = async[PureEffect] {
      val x = await(await(PureEffect.pure[PureEffect[a.type]](PureEffect.pure[a.type](a))))
      x.name
    }
    check(c)(_ == "a")
  }

  @Test def testAwaitOfBlockWithAwait() = {
    val c = async[PureEffect] {
      val x = await({ val u = await(PureEffect.pure(1)); PureEffect.pure[a.type](a) })
      x.name
    }
    check(c)(_ == "a")
  }

  @Test def testArgument() = {
    val c = async[PureEffect] {
      nm(await(PureEffect.pure[a.type](a)))
    }
    check(c)(_ == "a")
  }

  @Test def testUnion() = {
    val c = async[PureEffect] {
      val x = await(PureEffect.pure[a.type | b.type](b))
      x.name
    }
    check(c)(_ == "b")
  }

  @Test def testAssign() = {
    val c = async[PureEffect] {
      var v: Holder = b
      v = await(PureEffect.pure[a.type](a))
      v.name
    }
    check(c)(_ == "a")
  }

  @Test def testIfBranches() = {
    val c = async[PureEffect] {
      val x = if (a.name == "a") await(PureEffect.pure[a.type](a)) else await(PureEffect.pure[b.type](b))
      x.name
    }
    check(c)(_ == "a")
  }

  @Test def testIfAsResult() = {
    val c: PureEffect[Holder] = async[PureEffect] {
      if (a.name == "a") await(PureEffect.pure[a.type](a)) else b
    }
    check(c)(_ eq a)
  }

  @Test def testMatchCase() = {
    val c = async[PureEffect] {
      val x = a.name match
        case "a" => await(PureEffect.pure[a.type](a))
        case _   => b
      x.name
    }
    check(c)(_ == "a")
  }

  @Test def testLambdaBody() = {
    val c = async[PureEffect] {
      List(1, 2).map(i => await(PureEffect.pure[a.type](a))).map(_.name)
    }
    check(c)(_ == List("a", "a"))
  }

  @Test def testByNameArgument() = {
    val c = async[PureEffect] {
      Option.empty[Holder].getOrElse(await(PureEffect.pure[a.type](a))).name
    }
    check(c)(_ == "a")
  }

  @Test def testBlock() = {
    val c = async[PureEffect] {
      val x = { val u = 1; await(PureEffect.pure[a.type](a)) }
      x.name + 1
    }
    check(c)(_ == "a1")
  }

  @Test def testNestedAsync() = {
    val c = async[PureEffect] {
      val inner = async[PureEffect] { await(PureEffect.pure[a.type](a)) }
      await(inner).name
    }
    check(c)(_ == "a")
  }

  @Test def testSelectedAwaited() = {
    val box = Box(PureEffect.pure[a.type](a))
    val c = async[PureEffect] {
      val x = await(box.fa)
      x.name
    }
    check(c)(_ == "a")
  }

  @Test def testDiscarded() = {
    val c = async[PureEffect] {
      await(PureEffect.pure[a.type](a))
      1
    }
    check(c)(_ == 1)
  }

  @Test def testLiteral() = {
    val c = async[PureEffect] {
      val x = await(PureEffect.pure[1](1))
      x + await(PureEffect.pure["a"]("a")).length
    }
    check(c)(_ == 2)
  }

  @Test def testAbstractMonad() = {
    check(generic[PureEffect](a)(PureEffect.pure[a.type](a)))(_ == "a")
  }

}

object TestAwaitSingletonInvariant {

  class Holder(val name: String)

  class Box[T](val fa: PureEffect[T])

  def nm(h: Holder): String = h.name

  def generic[F[_]: CpsMonad](h: Holder)(fa: F[h.type]): F[String] = async[F] {
    val x = await(fa)
    x.name
  }

}
