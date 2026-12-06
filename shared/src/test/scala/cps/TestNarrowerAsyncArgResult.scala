package cps

import org.junit.Test

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global

import cps.testconfig.given
import cps.monads.given
import cps.pe.{PureEffect, given}
import cps.util.FutureCompleter

/** An async lambda body or an async by-name argument, whose type is narrower than the result type which the callee expects: with an
  * invariant (here: abstract) `F`, `F[Circle | Square]` does not conform to `F[Shape]`
  * (https://github.com/dotty-cps-async/dotty-cps-async/issues/187).
  */
class TestNarrowerAsyncArgResult {

  import TestNarrowerAsyncArgResult.*

  val r: () => Future[Int] = () => Future.successful(1)

  @Test def testBranchesOfSubtypes() = {
    FutureCompleter(shapes(r).map(x => assert(x == List(Square(1), Square(2)), s"x=$x")))
  }

  @Test def testBranchesOfSubtypesAfterAwait() = {
    FutureCompleter(shapesAfterAwait(r).map(x => assert(x == List(Square(1), Square(2)), s"x=$x")))
  }

  @Test def testMatchOfSubtypes() = {
    FutureCompleter(shapesMatch(r).map(x => assert(x == List(Circle(1), Square(2)), s"x=$x")))
  }

  @Test def testExplicitTypeArgument() = {
    FutureCompleter(anys(r).map(x => assert(x == List(2, 3), s"x=$x")))
  }

  @Test def testAwaitAsBody() = {
    FutureCompleter(anysAwait(r).map(x => assert(x == List(1, 1), s"x=$x")))
  }

  @Test def testDependentResultType() = {
    FutureCompleter(children(r).map(x => assert(x == List(1, 2), s"x=$x")))
  }

  @Test def testByNameArgument() = {
    FutureCompleter(orElse(r, None).map(x => assert(x == "b", s"x=$x")))
  }

  @Test def testByNameArgumentBranches() = {
    FutureCompleter(orElseShape(r, None).map(x => assert(x == Square(1), s"x=$x")))
  }

  @Test def testFlatMapOfSubtypes() = {
    FutureCompleter(flatMapped(r).map(x => assert(x == List(1, 2), s"x=$x")))
  }

  @Test def testPartialFunctionOfSubtypes() = {
    FutureCompleter(collected(r).map(x => assert(x == List(Square(1), Circle(2)), s"x=$x")))
  }

  @Test def testFoldWithAsyncZero() = {
    FutureCompleter(folded(r).map(x => assert(x == Square(3), s"x=$x")))
  }

  @Test def testSyncLambdaWithAsyncByName() = {
    FutureCompleter(foldedOption(r, None).map(x => assert(x == Circle(1), s"x=$x")))
  }

  @Test def testSyncLambdaWithAsyncByNameNotUsed() = {
    FutureCompleter(foldedOption(r, Some(2)).map(x => assert(x == Square(2), s"x=$x")))
  }

  @Test def testBodyInMonad() = {
    val c = async[Future] {
      List(1, 2).map[Any](x => { await(r()); Future.successful(x) })
    }
    FutureCompleter(c.map(x => assert(x.forall(_.isInstanceOf[Future[?]]), s"x=$x")))
  }

  @Test def testMatchWithAwaitCases() = {
    val c = async[Future] {
      List(1, 2).map[Any](x =>
        x match
          case 1 => await(r())
          case _ => await(r()) + 1
      )
    }
    FutureCompleter(c.map(x => assert(x == List(1, 2), s"x=$x")))
  }

  @Test def testAwaitAsLastInBlock() = {
    FutureCompleter(anysBlockAwait(r).map(x => assert(x == List(1, 1), s"x=$x")))
  }

  @Test def testValAsLastInBlock() = {
    FutureCompleter(anysBlockVal(r).map(x => assert(x == List(2, 3), s"x=$x")))
  }

  @Test def testCallAsLastInBlock() = {
    FutureCompleter(anysBlockCall(r).map(x => assert(x == List("1", "1"), s"x=$x")))
  }

  @Test def testAwaitInBranch() = {
    FutureCompleter(anysBranchAwait(r).map(x => assert(x == List(1, "s"), s"x=$x")))
  }

  @Test def testNestedLambda() = {
    FutureCompleter(nested(r).map(x => assert(x == List(List(Square(1)), List(Square(2))), s"x=$x")))
  }

  @Test def testTry() = {
    // PureEffect is invariant
    val c: PureEffect[List[Any]] = async[PureEffect] {
      List(1, 2).map[Any] { x =>
        try await(PureEffect.pure(x))
        catch case ex: RuntimeException => "s"
      }
    }
    FutureCompleter(c.unsafeRunFuture().map(x => assert(x == List(1, 2), s"x=$x")))
  }

  @Test def testCovariantMonad() = {
    val c = async[Future] {
      List(1, 2).map[Any](x => await(r()) + x)
    }
    FutureCompleter(c.map(x => assert(x == List(2, 3), s"x=$x")))
  }

}

object TestNarrowerAsyncArgResult {

  trait Shape
  case class Circle(r: Int) extends Shape
  case class Square(a: Int) extends Shape

  class Node(val v: Int):
    class Child(val w: Int)
    def children: (Child, Child) = (Child(v), Child(v + 1))

  // branches of different subtypes, the expected type is their supertype
  def shapes[F[_]: CpsMonad](r: () => F[Int]): F[List[Shape]] = async[F] {
    val l: List[Shape] = List(1, 2).map(x => if (await(r()) > x) Circle(x) else Square(x))
    l
  }

  def shapesAfterAwait[F[_]: CpsMonad](r: () => F[Int]): F[List[Shape]] = async[F] {
    val l: List[Shape] = List(1, 2).map { x =>
      val y = await(r())
      if (await(r()) + y > x + 1) Circle(x) else Square(x)
    }
    l
  }

  def shapesMatch[F[_]: CpsMonad](r: () => F[Int]): F[List[Shape]] = async[F] {
    val l: List[Shape] = List(1, 2).map(x =>
      x match
        case 1 => { await(r()); Circle(x) }
        case _ => Square(x)
    )
    l
  }

  // an explicit type argument
  def anys[F[_]: CpsMonad](r: () => F[Int]): F[List[Any]] = async[F] {
    List(1, 2).map[Any](x => await(r()) + x)
  }

  def anysAwait[F[_]: CpsMonad](r: () => F[Int]): F[List[Any]] = async[F] {
    List(1, 2).map[Any](x => await(r()))
  }

  // a dependent result type
  def children[F[_]: CpsMonad](r: () => F[Int]): F[List[Int]] = async[F] {
    List(Node(1), Node(2)).map((n: Node) => { await(r()); n.children._1 }).map(_.w)
  }

  // a by-name argument
  def orElse[F[_]: CpsMonad](r: () => F[Int], o: Option[Any]): F[Any] = async[F] {
    o.getOrElse({ await(r()); "b" })
  }

  def orElseShape[F[_]: CpsMonad](r: () => F[Int], o: Option[Shape]): F[Shape] = async[F] {
    o.getOrElse(if (await(r()) > 1) Circle(1) else Square(1))
  }

  def flatMapped[F[_]: CpsMonad](r: () => F[Int]): F[List[Int]] = async[F] {
    List(1, 2).flatMap[Int](x => if (await(r()) > 0) List(x) else Vector(x))
  }

  def collected[F[_]: CpsMonad](r: () => F[Int]): F[List[Shape]] = async[F] {
    val l: List[Shape] = List(1, 2).collect {
      case x if x > 1 => { await(r()); Circle(x) }
      case x          => Square(x)
    }
    l
  }

  def folded[F[_]: CpsMonad](r: () => F[Int]): F[Shape] = async[F] {
    List(1, 2).foldLeft[Shape](Circle(await(r())))((s, x) => Square(x + await(r())))
  }

  // the lambda is sync, and shifted because of the by-name argument
  def foldedOption[F[_]: CpsMonad](r: () => F[Int], o: Option[Int]): F[Shape] = async[F] {
    o.fold[Shape]({ await(r()); Circle(1) })(x => Square(x))
  }

  def anysBlockAwait[F[_]: CpsMonad](r: () => F[Int]): F[List[Any]] = async[F] {
    List(1, 2).map[Any] { x =>
      val y = await(r())
      await(r())
    }
  }

  def anysBlockVal[F[_]: CpsMonad](r: () => F[Int]): F[List[Any]] = async[F] {
    List(1, 2).map[Any] { x =>
      val y = await(r())
      val z = y + x
      z
    }
  }

  def anysBlockCall[F[_]: CpsMonad](r: () => F[Int]): F[List[Any]] = async[F] {
    List(1, 2).map[Any] { x =>
      val y = await(r())
      String.valueOf(await(r()))
    }
  }

  def anysBranchAwait[F[_]: CpsMonad](r: () => F[Int]): F[List[Any]] = async[F] {
    List(1, 2).map[Any](x => if (x == 1) await(r()) else "s")
  }

  def nested[F[_]: CpsMonad](r: () => F[Int]): F[List[List[Shape]]] = async[F] {
    List(1, 2).map[List[Shape]](x => List(x).map(y => if (await(r()) > y) Circle(y) else Square(y)))
  }

}
