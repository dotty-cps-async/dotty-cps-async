package cps.plugin.forest

import dotty.tools.dotc.*
import core.*
import core.Constants.*
import core.Contexts.*
import core.Types.*
import core.Decorators.*
import core.Symbols.*
import core.Names.*
import ast.tpd.*
import cps.plugin.*
import cps.plugin.AsyncKind.Async
import cps.plugin.forest.cases.CpsCaseDef
import dotty.tools.dotc.ast.{tpd, untpd}
import dotty.tools.dotc.ast.untpd.TypedSplice

/** CpsTree -- transfomed element
  *
  * Hierarchy:
  *  CpsTree
  *    |- SyncCpsTree
  *    |    |- PureCpsTree
  *    |    |- UnitCpsTree
  *    |- AsyncCpsTree
  *    |    |-  AsyncTermCpsTree
  *    |    |-  AsyncBranchesCpsTree
  *    |    |    |- IfCpsTree
  *    |    |    |- MatchCpsTree
  *    |    | - MapCpsTree
  *    |    | - FlatMapCpsTree
  *    |- LambdaCpsTree
  *    |- OpaqueAsyncLambdaTermCpsTree
  *    |- SeqCpsTree
  *    |- BlockBoundsCpsTree
  *    |- SelectTypeApplyTypedCpsTree
  *    |- InlinedCpsTree(can-be-deleted)
  *    |- MemberDefCpsTree
  *    |- CallChainSubstCpsTree
  */
sealed trait CpsTree {

  /** origin term, used for diagnostics. TODO: only pos ?
    */
  def origin: Tree

  /** owner of term. At first this is the owner at origin, than can be changed via changeOwner
    */
  def owner: Symbol

  /** is this is a sync-tree ?
    */
  def unpure(using Context, CpsTopLevelContext): Option[Tree]

  def transformed(using Context, CpsTopLevelContext): Tree

  /** `F[valueType]`, or the shifted function type (`A => F[B]`) of an async lambda. (A value of a function type is `F[A => B]`.)
    */
  def transformedType(using Context, CpsTopLevelContext): Type =
    asyncKind match
      case AsyncKind.AsyncLambda(_) => CpsTransformHelper.cpsTransformedType(originType, tctx.monadType)
      case _                        => tctx.monadType.appliedTo(valueType)

  def asyncKind(using Context, CpsTopLevelContext): AsyncKind

  def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree

  def isOriginEqSync(using Context, CpsTopLevelContext): Boolean =
    unpure match
      case None             => false
      case Some(unpureTerm) => (unpureTerm eq origin)

  def originType(using Context): Type = origin.tpe

  /** The type of the value in the monad: the type argument of `F` in `transformed`, of `map` / `flatMap` / `pure`, of a parameter
    * which is bound to the value. Singleton types (also in an inferred union: the type of `if` / `match` with literals) are
    * widened, unless the value is used where they are required, see [[withExpectedType]].
    */
  def valueType(using Context, CpsTopLevelContext): Type = TransformUtil.realWiden(originType)

  /** The value is used where `expected` is required: the declared type of a val or a var, which it is bound or assigned to, the
    * result type of `async` or of a direct-style function. When [[valueType]] does not conform to `expected` (a literal or a
    * singleton type is required, `val s: "a" | "b" = await(f)`), the value is put into the monad with type `expected` itself: it
    * becomes [[valueType]]. (The term has a type, which conforms to `expected`.)
    *
    * The branches of `if` and `match` are put into the monad with type `expected` (see [[AsyncBranchesCpsTree]]). An async term,
    * which was built with the widened type (`try` with async parts), stays as it is.
    */
  def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree = this

  def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree

  /** let we have block {A; B} cps({A;B}) = cps(A).appendInBlock(cps(B))
    */
  def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    asyncKind match
      case AsyncKind.Sync =>
        SeqCpsTree(EmptyTree, owner, IndexedSeq(this), next.changeOwner(owner))
      case AsyncKind.Async(_) =>
        next.asyncKind match
          case AsyncKind.Sync | _: AsyncKind.AsyncLambda =>
            MapCpsTree(EmptyTree, owner, this, MapCpsTreeArgument(None, next))
          case AsyncKind.Async(_) =>
            FlatMapCpsTree(EmptyTree, owner, this, FlatMapCpsTreeArgument(None, next))
      case AsyncKind.AsyncLambda(_) =>
        // TODO: warning about unused lambda function
        SeqCpsTree(EmptyTree, owner, IndexedSeq(this), next.changeOwner(owner))
  }

  /** @returns
    *   a copy of cpstree with origin set to origin. TODO: remove
    */
  def withOrigin(term: Tree): CpsTree

  def changeOwner(newOwner: Symbol)(using Context): CpsTree

  /** apply runtime await. If this CpsTree is adync lambda f: x1...xn => F[y] transform one to f' =
    * summon[RuntiemAwait[F].await(f(x1..xN))(monad,monad-context)] and return CpsTree with f' in unpure otherwise - unchanged or
    * throw error TODO: move to Lambda
    *
    * precondition: kind <: AsyncLambda(*)
    */
  def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree

  def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree =
    SelectTypeApplyTypedCpsTree(
      List(SelectTypeApplyTypedCpsTree.OpSelect(origin)),
      this,
      origin
    )

  def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree =
    SelectTypeApplyTypedCpsTree(
      List(SelectTypeApplyTypedCpsTree.OpTyped(origin)),
      this,
      origin
    )

  def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree =
    SelectTypeApplyTypedCpsTree(
      List(SelectTypeApplyTypedCpsTree.OpTypeApply(origin)),
      this,
      origin
    )

  def show(using Context): String

  def tctx(using CpsTopLevelContext): CpsTopLevelContext =
    summon[CpsTopLevelContext]

}

/*

  Block(DefDef(....), ref(closure))

  Block(List(valDef,valDef), expr)
  { v1=.., v2=..,  expr }



 */
object CpsTree {

  def unchangedPure(origin: Tree, owner: Symbol): PureCpsTree =
    PureCpsTree(origin, owner, origin)

  def pure(origin: Tree, owner: Symbol, changed: Tree): PureCpsTree =
    PureCpsTree(origin, owner, changed)

  def impure(origin: Tree, owner: Symbol, impure: Tree, internalKind: AsyncKind): CpsTree =
    AsyncTermCpsTree(origin, owner, impure, internalKind)

  def unit(owner: Symbol)(using Context): SyncCpsTree =
    UnitCpsTree(Literal(Constant(())), owner)

  def lambda(origin: Tree, owner: Symbol, ddef: DefDef, closure: Closure, transformedBody: CpsTree): CpsTree =
    LambdaCpsTree(origin, owner, ddef, closure.tpt.tpe, transformedBody)

  // TODO: add optional inpure
  def opaqueAsyncLambda(origin: Tree, owner: Symbol, changed: Tree, bodyKind: AsyncKind): OpaqueAsyncLambdaTermCpsTree =
    OpaqueAsyncLambdaTermCpsTree(origin, owner, changed, bodyKind)

}

sealed trait SyncCpsTree extends CpsTree {

  override def asyncKind(using Context, CpsTopLevelContext): AsyncKind = AsyncKind.Sync

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = this

  def getUnpure(using Context, CpsTopLevelContext): Tree

  override def unpure(using Context, CpsTopLevelContext): Option[Tree] = Some(getUnpure)

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    val pureName = "pure".toTermName
    // TODO: setPos
    Apply(
      TypeApply(
        Select(tctx.cpsMonadRef, pureName),
        List(TypeTree(valueType))
      ),
      List(getUnpure)
    )
      .withSpan(origin.span)
      .withType(transformedType)
  }

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree =
    // not needed
    this

}

/** @param keptType
  *   the value type, which is required where the value is used, see [[CpsTree.withExpectedType]]
  */
case class PureCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    val term: Tree,
    val keptType: Option[Type] = None
) extends SyncCpsTree {

  override def originType(using Context): Type =
    term.tpe

  override def valueType(using Context, CpsTopLevelContext): Type =
    keptType.getOrElse(super.valueType)

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    if (valueType <:< expected || !(term.tpe <:< expected)) then this
    else copy(keptType = Some(expected))

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    if (originType =:= ntpe) then this
    else
      // TODO: check origin <:< ntpe?
      PureCpsTree(origin, owner, Typed(term, TypeTree(ntpe)))
  }

  override def unpure(using Context, CpsTopLevelContext) = Some(term)

  override def getUnpure(using Context, CpsTopLevelContext) = term

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree =
    SeqCpsTree(origin, owner, IndexedSeq(this), next.changeOwner(owner))

  override def withOrigin(term: Tree): PureCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) =
    if (origin eq term) then
      val nTerm = term.changeOwner(owner, newOwner)
      PureCpsTree(nTerm, newOwner, nTerm, keptType)
    else PureCpsTree(origin.changeOwner(owner, newOwner), newOwner, term.changeOwner(owner, newOwner), keptType)

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    if (isOriginEqSync && (origin.qualifier eq this.origin)) {
      CpsTree.unchangedPure(origin, owner)
    } else {
      CpsTree.pure(origin, owner, Select(term, Types.TermRef(term.tpe, origin.symbol)))
      // super.select(origin)
    }
  }

  override def typed(originTyped: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    if (isOriginEqSync && (originTyped.expr eq this.origin))
      val r = CpsTree.unchangedPure(originTyped, owner)
      if (owner eq originTyped.symbol.owner)
        r
      else
        r.changeOwner(originTyped.symbol.owner)
    else super.typed(originTyped)
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree =
    if (isOriginEqSync && origin.fun.eq(this.origin))
      val r = CpsTree.unchangedPure(origin, owner)
      if (owner eq origin.symbol.owner)
        r
      else
        r.changeOwner(origin.symbol.owner)
    else super.typeApply(origin)

  override def show(using Context): String = {
    s"PureCpsTree(t=${term.show})"
  }

}

/** seq, representing block which can be appended. Only last element can be async here, others are always sync.
  */
case class SeqCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    prevs: IndexedSeq[CpsTree],
    last: CpsTree
) extends CpsTree {

  override def asyncKind(using Context, CpsTopLevelContext) = last.asyncKind

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = {
    val normalizedLast = last.normalizeAsyncKind
    if (normalizedLast eq last) then this
    else SeqCpsTree(origin, owner, prevs, normalizedLast)
  }

  override def originType(using Context): Type =
    last.originType

  override def valueType(using Context, CpsTopLevelContext): Type =
    last.valueType

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    copy(last = last.withExpectedType(expected))

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree =
    SeqCpsTree(origin, owner, prevs, last.castOriginType(ntpe))

  // The statements stay before the last element, also when it is a lambda: they are evaluated once, with the block,
  // and the lambda keeps its closure type (as a partial function).
  // (https://github.com/dotty-cps-async/dotty-cps-async/issues/196, #210)
  override def unpure(using Context, CpsTopLevelContext) = {
    if (prevs.isEmpty) then last.unpure
    else
      last.asyncKind match
        case AsyncKind.Sync | AsyncKind.AsyncLambda(_) =>
          last.unpure.map(tlast => Block(unpureStats, tlast.changeOwner(last.owner, owner)).withSpan(origin.span))
        case _ =>
          None
  }

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    if (prevs.isEmpty) then last.transformed
    else Block(unpureStats, last.transformed.changeOwner(last.owner, owner)).withSpan(origin.span)
  }

  /** the statements of the block (all are sync), in the owner of the block.
    */
  def unpureStats(using Context, CpsTopLevelContext): List[Tree] =
    prevs.map(t => t.unpure.get.changeOwner(t.owner, owner)).toList

  // TODO: add span for error reporing
  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    last.asyncKind match
      case AsyncKind.Sync =>
        SeqCpsTree(origin, owner, prevs.appended(last), next)
      case AsyncKind.Async(_) =>
        SeqCpsTree(origin, owner, prevs, last.appendInBlock(next))
      case AsyncKind.AsyncLambda(_) =>
        throw CpsTransformException("Unused AsyncLambda ", origin.srcPos)
  }

  override def withOrigin(term: Tree): SeqCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) = {
    copy(owner = newOwner, prevs = prevs.map(_.changeOwner(newOwner)), last = last.changeOwner(newOwner))
  }

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree =
    copy(last = last.applyRuntimeAwait(runtimeAwait))

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    copy(last = last.select(origin))
  }

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    copy(last = last.typed(origin))
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree = {
    copy(last = last.typeApply(origin))
  }

  override def show(using Context): String = {
    val COMMA = ","
    s"SeqCpsTree(${prevs.map(_.show).mkString(COMMA)},${last.show})"
  }

}

object SeqCpsTree {}

sealed trait AsyncCpsTree extends CpsTree {

  def internalAsyncKind(using Context, CpsTopLevelContext): AsyncKind

  override def asyncKind(using Context, CpsTopLevelContext) = AsyncKind.Async(internalAsyncKind)

  override def unpure(using Context, CpsTopLevelContext) = None

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree =
    val tctx = summon[CpsTopLevelContext]
    val awaitMethod = Select(runtimeAwait, "await".toTermName)
    val tree = Apply(
      Apply(
        TypeApply(awaitMethod, List(TypeTree(valueType))),
        List(transformed)
      ),
      List(
        tctx.cpsMonadRef,
        tctx.cpsDirectOrSimpleContextRef
      )
    ).withSpan(origin.span)
    CpsTree.pure(origin, owner, tree)

}

case class AsyncTermCpsTree(
    override val origin: Tree,
    override val owner: Symbol,

    /** Already transformed tree with changed owner.
      */
    val transformedTree: Tree,
    val vInternalAsyncKind: AsyncKind,

    /** the value type, which is required where the value is used, see [[CpsTree.withExpectedType]] */
    val keptType: Option[Type] = None
) extends AsyncCpsTree {

  override def internalAsyncKind(using Context, CpsTopLevelContext): AsyncKind =
    vInternalAsyncKind

  override def valueType(using Context, CpsTopLevelContext): Type =
    keptType.getOrElse(super.valueType)

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    if (valueType <:< expected) then this
    else if (transformedTree.tpe <:< tctx.monadType.appliedTo(expected)) then copy(keptType = Some(expected))
    else this

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    if (origin.tpe =:= ntpe) then this
    else typed(Typed(origin, TypeTree(ntpe)).withSpan(origin.span))
  }

  override def asyncKind(using Context, CpsTopLevelContext): AsyncKind =
    AsyncKind.Async(internalAsyncKind)

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree =
    internalAsyncKind match
      case AsyncKind.Sync => this
      case AsyncKind.Async(internalKind2) =>
        val valueToFlat = TypedSplice(transformedTree)
        val flatten = ctx
          .withOwner(owner)
          .typer
          .typed(
            untpd
              .Apply(
                untpd.Select(
                  untpd.TypedSplice(summon[CpsTopLevelContext].cpsMonadRef),
                  "flatten".toTermName
                ),
                List(valueToFlat)
              )
              .withSpan(origin.span)
          )
        AsyncTermCpsTree(origin, owner, flatten, internalKind2).normalizeAsyncKind
      case AsyncKind.AsyncLambda(_) =>
        throw CpsTransformException("Unexpected lambda expression in async term ", origin.srcPos)

  override def transformed(using Context, CpsTopLevelContext): Tree =
    transformedTree

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    next.asyncKind match
      case AsyncKind.Async(_) =>
        FlatMapCpsTree(origin, owner, this, FlatMapCpsTreeArgument(None, next))
      case _ =>
        MapCpsTree(origin, owner, this, MapCpsTreeArgument(None, next))
  }

  override def withOrigin(term: Tree): AsyncTermCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) = {
    copy(owner = newOwner, transformedTree = transformedTree.changeOwner(owner, newOwner))
  }

  override def show(using Context): String = {
    s"AsyncTermCpsTree(t=${transformedTree.show}, k=Async(${vInternalAsyncKind}))"
  }

}

/** `if` or `match` with async branches and a sync condition or selector. The branches stay cps trees until the tree is built, so
  * that they are put into the monad with the value type, which is known only where the value is used (see
  * [[CpsTree.withExpectedType]]):
  * {{{
  *   val s: "a" | "b" = if (c) { await(f); "a" } else "b"
  * }}}
  * (https://github.com/dotty-cps-async/dotty-cps-async/issues/200).
  *
  * The condition, the selector, the patterns and the branches stay in the owner of the origin term (`branchesOwner`): the built
  * tree is moved to `owner` as a whole, as the symbols, which are bound in a pattern, are used in the guard and in the body.
  */
sealed trait AsyncBranchesCpsTree extends AsyncCpsTree {

  def branchesOwner: Symbol

  def branches: List[CpsTree]

  def vInternalAsyncKind: AsyncKind

  /** the value type, which is required where the value is used, see [[CpsTree.withExpectedType]] */
  def keptType: Option[Type]

  def withBranches(branches: List[CpsTree], origin: Tree, keptType: Option[Type]): AsyncBranchesCpsTree

  /** the tree with the transformed branches, in `branchesOwner` */
  def build(transformedBranches: List[Tree])(using Context): Tree

  override def internalAsyncKind(using Context, CpsTopLevelContext): AsyncKind =
    vInternalAsyncKind

  override def valueType(using Context, CpsTopLevelContext): Type =
    keptType.getOrElse(super.valueType)

  // Each branch is put into the monad with type `expected`. A branch of a narrower type, which stays `F` of this type (`throw`,
  // `await` of `F["a"]`), is cast to `expected`: with an invariant `F`, `F[Nothing]` does not conform to `F[expected]`.
  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    if (valueType <:< expected || vInternalAsyncKind != AsyncKind.Sync) then this
    else
      val expectedInMonad = tctx.monadType.appliedTo(expected)
      val nBranches = branches.map { branch =>
        val nBranch = branch.withExpectedType(expected)
        if (!(nBranch.transformedType <:< expectedInMonad) && branch.originType <:< expected) then branch.castOriginType(expected)
        else nBranch
      }
      if (nBranches.forall(_.transformedType <:< expectedInMonad)) then withBranches(nBranches, origin, Some(expected))
      else this

  // the value of each branch is cast
  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree =
    if (originType =:= ntpe) then this
    else withBranches(branches.map(_.castOriginType(ntpe)), Typed(origin, TypeTree(ntpe)).withSpan(origin.span), None)

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree =
    if (vInternalAsyncKind == AsyncKind.Sync) then this
    else AsyncTermCpsTree(origin, owner, transformed, vInternalAsyncKind).normalizeAsyncKind

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    val branchesCtx = summon[Context].withOwner(branchesOwner)
    build(branches.map(_.transformed(using branchesCtx)))(using branchesCtx)
      .withSpan(origin.span)
      .changeOwner(branchesOwner, owner)
  }

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    next.asyncKind match
      case AsyncKind.Async(_) =>
        FlatMapCpsTree(origin, owner, this, FlatMapCpsTreeArgument(None, next))
      case _ =>
        MapCpsTree(origin, owner, this, MapCpsTreeArgument(None, next))
  }

}

/** @param cond
  *   the sync condition
  */
case class IfCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    override val branchesOwner: Symbol,
    cond: Tree,
    thenp: CpsTree,
    elsep: CpsTree,
    override val vInternalAsyncKind: AsyncKind,
    override val keptType: Option[Type] = None
) extends AsyncBranchesCpsTree {

  override def branches: List[CpsTree] = List(thenp, elsep)

  override def withBranches(branches: List[CpsTree], origin: Tree, keptType: Option[Type]): IfCpsTree =
    branches match
      case List(nThenp, nElsep) => copy(origin = origin, thenp = nThenp, elsep = nElsep, keptType = keptType)
      case _                    => throw CpsTransformException("IfCpsTree: two branches expected", origin.srcPos)

  override def build(transformedBranches: List[Tree])(using Context): Tree =
    transformedBranches match
      case List(tThenp, tElsep) => If(cond, tThenp, tElsep)
      case _                    => throw CpsTransformException("IfCpsTree: two branches expected", origin.srcPos)

  override def withOrigin(term: Tree): IfCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context): IfCpsTree =
    copy(owner = newOwner)

  override def show(using Context): String =
    s"IfCpsTree(${cond.show},${thenp.show},${elsep.show})"

}

/** @param selector
  *   the sync selector
  * @param cases
  *   the cases, with bodies of the type of the match, which fit its async kind
  */
case class MatchCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    override val branchesOwner: Symbol,
    selector: Tree,
    cases: List[CpsCaseDef],
    override val vInternalAsyncKind: AsyncKind,
    override val keptType: Option[Type] = None
) extends AsyncBranchesCpsTree {

  override def branches: List[CpsTree] = cases.map(_.cpsBody)

  override def withBranches(branches: List[CpsTree], origin: Tree, keptType: Option[Type]): MatchCpsTree =
    copy(origin = origin, cases = cases.zip(branches).map((c, b) => c.copy(cpsBody = b)), keptType = keptType)

  override def build(transformedBranches: List[Tree])(using Context): Tree =
    Match(selector, cases.zip(transformedBranches).map((c, b) => CaseDef(c.origin.pat, c.origin.guard, b)))

  override def withOrigin(term: Tree): MatchCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context): MatchCpsTree =
    copy(owner = newOwner)

  override def show(using Context): String =
    s"MatchCpsTree(${selector.show},${cases.map(_.cpsBody.show).mkString(",")})"

}

case class MapCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    val mapSource: CpsTree,
    val mapFun: MapCpsTreeArgument //  lambda function
)(using Context, CpsTopLevelContext)
    extends AsyncCpsTree {

  mapSource.asyncKind match
    case AsyncKind.AsyncLambda(bodyKind) =>
      throw CpsTransformException("Invalid construnctior: AsyncLambda as mapSource", origin.srcPos)
    case _ =>
    // all ok, do nothing

  override def originType(using Context): Type =
    mapFun.body.originType

  override def valueType(using Context, CpsTopLevelContext): Type =
    mapFun.body.valueType

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    copy(mapFun = mapFun.copy(body = mapFun.body.withExpectedType(expected)))

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    if (ntpe =:= originType) then this
    else copy(mapFun = mapFun.copy(body = mapFun.body.castOriginType(ntpe)))
  }

  override def internalAsyncKind(using Context, CpsTopLevelContext) =
    mapSource.asyncKind match
      case AsyncKind.Sync                => AsyncKind.Sync
      case AsyncKind.Async(internalKind) => internalKind
      case AsyncKind.AsyncLambda(bodyKind) =>
        throw CpsTransformException("Lambda can't be mapSource", origin.srcPos)

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = {
    val normalizedSource = mapSource.normalizeAsyncKind
    if (normalizedSource eq mapSource) then this
    else MapCpsTree(origin, owner, normalizedSource, mapFun)
  }

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    val tctx = summon[CpsTopLevelContext]
    mapSource.unpure match
      case None =>
        val mapName = "map".toTermName
        Apply(
          Apply(
            TypeApply(
              Select(tctx.cpsMonadRef, mapName),
              List(TypeTree(mapSource.valueType), TypeTree(valueType))
            ),
            List(mapSource.transformed)
          ),
          List(mapFun.makeLambda(this))
        ).withSpan(origin.span)
      case Some(unpureTerm) =>
        if (!(unpureTerm eq origin)) {
          Apply(mapFun.makeLambda(this), List(unpureTerm))
            .withSpan(origin.span)
        } else {
          origin
        }
  }

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    next.asyncKind match
      case AsyncKind.Async(_) =>
        FlatMapCpsTree(origin, owner, mapSource, FlatMapCpsTreeArgument(mapFun.optParam, mapFun.body.appendInBlock(next)))
      case _ =>
        MapCpsTree(origin, owner, mapSource, MapCpsTreeArgument(mapFun.optParam, mapFun.body.appendInBlock(next)))
  }

  override def withOrigin(term: Tree): MapCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) =
    // TODO: think about mapFun
    copy(owner = newOwner, mapSource = mapSource.changeOwner(newOwner))

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    copy(mapFun = mapFun.copy(body = mapFun.body.select(origin)))
  }

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    copy(mapFun = mapFun.copy(body = mapFun.body.typed(origin)))
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree = {
    copy(mapFun = mapFun.copy(body = mapFun.body.typeApply(origin)))
  }

  override def show(using Context): String = {
    s"MapCpsTree(${mapSource.show},${mapFun.show})"
  }

}

/*
object MapCpsTree {

  def apply(origin: Tree,
            owner: Symbol,
            mapSource: CpsTree,
            mapFun: MapCpsTreeArgument
           )(using Context): MapCpsTree = {
    mapSource.asyncKind match
      case AsyncKind.AsyncLambda(bodyKind) =>
          throw CpsTransformException("Invalid construnctior: AsyncLambda as mapSource", origin.srcPos)
      case _ =>
          new MapCpsTree(origin, owner, mapSource, mapFun)
  }

}

 */

object MapCpsTreeArgument {

  /** The type of the parameter of a `map` / `flatMap` lambda, which is bound to a value of type `valueType`: its declared type
    * (also a singleton type: `val cur: a.type`, `xAssign` for `var cur: a.type`), widened when the value type does not conform to
    * it.
    */
  def boundParamType(param: ValDef, valueType: Type)(using Context): Type =
    val declared = param.symbol.info
    if (valueType <:< declared) then declared else declared.widen

}

case class MapCpsTreeArgument(
    optParam: Option[ValDef],
    body: CpsTree
) {

  def makeLambda(mapCpsTree: MapCpsTree)(using Context, CpsTopLevelContext): Block = {
    body.unpure match
      case None =>
        throw CpsTransformException("attempt use MapCpsTree with async argumemt. use FlatMapCpsTree instead", body.origin.srcPos)
      case Some(syncBody) =>
        val owner = mapCpsTree.owner
        val param = optParam match
          case Some(p) => p.changeOwner(p.symbol.owner, owner)
          case None =>
            val sym =
              newSymbol(owner, "_unused".toTermName, Flags.EmptyFlags, mapCpsTree.mapSource.valueType, Symbols.NoSymbol)
            ValDef(sym, EmptyTree)
        val paramType = MapCpsTreeArgument.boundParamType(param, mapCpsTree.mapSource.valueType)
        TransformUtil
          .makeLambda(List(param), body.valueType, owner, syncBody, body.owner, Some(List(paramType)))
          .withSpan(body.origin.span)
  }

  def show(using Context): String = {
    s"[${optParam.map(_.name).getOrElse("_unused")}=>${body.show}]"
  }

}

case class FlatMapCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    val flatMapSource: CpsTree,
    val flatMapFun: FlatMapCpsTreeArgument
) extends AsyncCpsTree {

  override def originType(using Context): Type =
    flatMapFun.body.originType

  override def valueType(using Context, CpsTopLevelContext): Type =
    flatMapFun.body.valueType

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    copy(flatMapFun = flatMapFun.copy(body = flatMapFun.body.withExpectedType(expected)))

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree =
    copy(flatMapFun = flatMapFun.copy(body = flatMapFun.body.castOriginType(ntpe)))

  override def internalAsyncKind(using Context, CpsTopLevelContext): AsyncKind =
    flatMapFun.body.asyncKind match
      case AsyncKind.Sync      => AsyncKind.Sync
      case AsyncKind.Async(ak) => ak
      case AsyncKind.AsyncLambda(x) =>
        throw CpsTransformException("Invalid flatMap - result of function body should not be lambda", origin.srcPos)

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = {
    val normalizedSource = flatMapSource.normalizeAsyncKind
    val normalizedBody = flatMapFun.body.normalizeAsyncKind
    if ((normalizedSource eq flatMapSource) && (normalizedBody eq flatMapFun.body)) then this
    else FlatMapCpsTree(origin, owner, normalizedSource, FlatMapCpsTreeArgument(flatMapFun.optParam, normalizedBody))
  }

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    val tctx = summon[CpsTopLevelContext]
    // TODO: optimization: check that argument is pure and switch to map
    val flatMapName = "flatMap".toTermName
    Apply(
      Apply(
        TypeApply(
          Select(tctx.cpsMonadRef, flatMapName),
          List(TypeTree(flatMapSource.valueType), TypeTree(valueType))
        ),
        List(flatMapSource.transformed)
      ),
      List(flatMapFun.makeLambda(this))
    ).withSpan(origin.span)
  }

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    FlatMapCpsTree(origin, owner, flatMapSource, FlatMapCpsTreeArgument(flatMapFun.optParam, flatMapFun.body.appendInBlock(next)))
  }

  override def withOrigin(term: Tree): FlatMapCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) =
    copy(owner = newOwner, flatMapSource = flatMapSource.changeOwner(newOwner))

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    // TODO:  check about asyncLambda in body
    val retval = copy(flatMapFun = flatMapFun.copy(body = flatMapFun.body.select(origin)))
    retval
  }

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    copy(flatMapFun = flatMapFun.copy(body = flatMapFun.body.typed(origin)))
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree = {
    copy(flatMapFun = flatMapFun.copy(body = flatMapFun.body.typeApply(origin)))
  }

  override def show(using Context): String = {
    s"FlatMapCpsTree(${flatMapSource.show},${flatMapFun.show})"
  }

}

case class FlatMapCpsTreeArgument(
    optParam: Option[ValDef],
    body: CpsTree
) {

  def makeLambda(cpsTree: FlatMapCpsTree)(using Context, CpsTopLevelContext): Block = {
    val owner = cpsTree.owner
    val param = optParam.getOrElse {
      val sym = newSymbol(owner, "_unused".toTermName, Flags.EmptyFlags, cpsTree.flatMapSource.valueType, Symbols.NoSymbol)
      ValDef(sym, EmptyTree)
    }
    val transformedBody = body.transformed(using summon[Context].withOwner(body.owner), summon[CpsTopLevelContext])
    val paramType = MapCpsTreeArgument.boundParamType(param, cpsTree.flatMapSource.valueType)
    TransformUtil
      .makeLambda(List(param), body.transformedType, owner, transformedBody, body.owner, Some(List(paramType)))
      .withSpan(body.origin.span)
  }

  def show(using Context): String =
    s"[${optParam.map(_.name).getOrElse("_unused")}] => ${body.show}"

}

/** lambda without type-params and one argument list.
  */
case class LambdaCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    val originDefDef: DefDef,
    val originClosureType: Type, // closure type,  can be partial function or SAM type
    val cpsBody: CpsTree
) extends CpsTree {

  if (originDefDef.paramss.length != 1) {
    throw new CpsTransformException("Lambda function can have only one parameter list", origin.srcPos)
  }

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree =
    if (ntpe =:= originType) then this
    else if (defn.isFunctionType(ntpe) || defn.isContextFunctionType(ntpe)) then
      ntpe match
        case AppliedType(ntpfun, ntpargs) =>
          // TODO: check that params are the same.
          val nResType = ntpargs.last
          copy(cpsBody = cpsBody.castOriginType(nResType), originClosureType = NoType)
        case _ =>
          throw CpsTransformException(
            s"Can't cast lambda to type ${ntpe.show}: expected AppliedType but have ${ntpe}",
            origin.srcPos
          )
    else if (ntpe <:< defn.PartialFunctionOf(WildcardType, WildcardType)) then
      // TODO: make this forany SAM type
      LambdaCpsTree(origin, owner, originDefDef, ntpe, cpsBody)
    else throw CpsTransformException(s"Can't cast lambda to type ${ntpe.show}: expected function type", origin.srcPos)

  override def asyncKind(using Context, CpsTopLevelContext) = AsyncKind.AsyncLambda(cpsBody.asyncKind)

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = {
    val normalizedBody = cpsBody.normalizeAsyncKind
    if (normalizedBody eq cpsBody) then this
    else LambdaCpsTree(origin, owner, originDefDef, originClosureType, normalizedBody)
  }

  override def unpure(using Context, CpsTopLevelContext): Option[Tree] = {
    cpsBody.unpure match
      case None => None
      case Some(unpureBody) =>
        origin match
          case b: Block if (b.stats.head eq originDefDef) && cpsBody.isOriginEqSync =>
            Some(origin)
          case _ =>
            val tpe = createUnshiftedType()
            val meth = Symbols.newAnonFun(owner, tpe)
            val closure = Closure(
              meth,
              { tss =>
                TransformUtil
                  .substParams(unpureBody, originParams, tss.head)
                  .changeOwner(cpsBody.owner, meth)
              },
              Nil,
              originClosureType
            )
            val typedClosure = if (defn.isFunctionType(origin.tpe.widen) || tpe <:< origin.tpe.widen) then {
              closure
            } else {
              Typed(closure, TypeTree(origin.tpe.widen))
            }
            Some(typedClosure)
  }

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    val tpe = createShiftedType()
    val meth = Symbols.newAnonFun(owner, tpe)
    // here cpsBody is received in other context
    // .  TODO:  check ownitu in cpsBody.transformed
    val newClosureType = if (originClosureType.exists) {
      if (originClosureType <:< defn.PartialFunctionOf(WildcardType, WildcardType)) {
        val targs = originClosureType.baseType(defn.PartialFunctionClass) match
          case AppliedType(_, args) => args
          case _ => throw CpsTransformException(s"Can't extract type arguments from ${originClosureType.show}", origin.srcPos)
        defn.PartialFunctionOf(targs.head, cpsBody.transformedType.widen)
      } else if (defn.isFunctionType(originClosureType)) {
        // can use NoType [TODO:  try to find example where this is matter and better use transformed function type]
        NoType
      } else if (defn.isContextFunctionType(originClosureType)) {
        // context type mapped to simple function type in transformed version, because of compability with macro variabt
        // (where is impossible to create context function)
        NoType
      } else {
        // we alse have Conversion, ...
        NoType
        // throw CpsTransformException(s"Can't shift SAM type ${originClosureType.show}",origin.srcPos)
      }
    } else {
      NoType
    }
    // ExpandSAMs builds `isDefinedAt` and `applyOrElse` of a partial function from the cases of the match in the closure
    // body, so for a sync body (`pure(x match ...)`) `pure` is applied in each case.
    val closureBody =
      if (newClosureType.exists && newClosureType <:< defn.PartialFunctionOf(WildcardType, WildcardType)) then
        (cpsBody.asyncKind, cpsBody.unpure) match
          case (AsyncKind.Sync, Some(m: Match)) =>
            val resType = cpsBody.valueType
            cpy.Match(m)(
              m.selector,
              m.cases.map { cd =>
                cpy.CaseDef(cd)(body =
                  Apply(TypeApply(Select(tctx.cpsMonadRef, "pure".toTermName), List(TypeTree(resType))), List(cd.body))
                    .withSpan(cd.body.span)
                    .withType(cpsBody.transformedType)
                )
              }
            )
          case _ => cpsBody.transformed
      else cpsBody.transformed
    Closure(
      meth,
      { tss => TransformUtil.substParams(closureBody, originParams, tss.head).changeOwner(cpsBody.owner, meth) },
      Nil,
      newClosureType
    )
  }

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = {
    SeqCpsTree(EmptyTree, owner, IndexedSeq(this), next.changeOwner(owner))
  }

  override def withOrigin(term: Tree): LambdaCpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) =
    copy(owner = newOwner)

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree =
    cpsBody.asyncKind match
      case AsyncKind.Sync =>
        // if we can restore origin fun, don't need apply awakt
        this
      case AsyncKind.Async(internal) =>
        val awaitMethod = Select(runtimeAwait, "await".toTermName)
        // TODO: write a test, when originType is a SAM type
        val mt = TransformUtil.lambdaMethodType(
          originParams,
          originParams.map(_.tpe.widen),
          cpsBody.valueType
        )
        val meth = Symbols.newAnonFun(owner, mt)
        def applyAwait(tree: Tree): Tree =
          Apply(
            Apply(
              TypeApply(awaitMethod, List(TypeTree(cpsBody.valueType))),
              List(tree)
            ),
            List(
              tctx.cpsNonDirectContext
            )
          ).withSpan(tree.span)
        // ExpandSAMs builds `isDefinedAt` and `applyOrElse` of a partial function from the cases of the match in the closure
        // body, so `await` is applied in each case and the match stays on top
        // (https://github.com/dotty-cps-async/dotty-cps-async/issues/197)
        val transformedBody = cpsBody.transformed
        val isPartialFunction = originClosureType.exists && originClosureType.derivesFrom(defn.PartialFunctionClass)
        val nBody =
          if (isPartialFunction && TransformUtil.isTopMatch(originDefDef.rhs)) then
            TransformUtil.mapTopMatchCases(transformedBody)(applyAwait).getOrElse {
              // await of the whole body would make the partial function defined everywhere
              throw CpsTransformException(
                s"Can't apply runtime await to partial function: the transformed body is not a match: ${transformedBody.show}",
                origin.srcPos
              )
            }
          else applyAwait(transformedBody)
        // the type of a function or a context function is not kept: the new method is a plain one, as before.
        val closureType =
          if (defn.isFunctionType(originClosureType) || defn.isContextFunctionType(originClosureType)) then NoType
          else originClosureType
        val closure = Closure(
          meth,
          tss => TransformUtil.substParams(nBody, originParams, tss.head).changeOwner(cpsBody.owner, meth),
          Nil,
          closureType
        )
        CpsTree.pure(origin, owner, closure)
      case AsyncKind.AsyncLambda(internalAsync) =>
        cpsBody.unpure match
          case None =>
            val nCpsBody = cpsBody.applyRuntimeAwait(runtimeAwait)
            LambdaCpsTree(origin, owner, originDefDef, originClosureType, nCpsBody)
          case Some(_) =>
            this

  override def show(using Context): String = {
    def showParamClause(params: ParamClause): String = {
      val ub = params.map(_.show).mkString(",")
      s"($ub)"
    }
    val originParams = originDefDef.paramss.map(showParamClause(_)).mkString("")
    s"LambdaCpsTree(${originParams},${cpsBody.show})"
  }

  private def originParams(using Context) = originDefDef.termParamss.head

  private def createShiftedType()(using Context, CpsTopLevelContext): Type = {
    val params = originDefDef.termParamss.head
    val retval = if (originDefDef.tpe <:< defn.PartialFunctionOf(WildcardType, WildcardType)) {
      ???
    } else TransformUtil.lambdaMethodType(params, params.map(_.tpe.widen), cpsBody.transformedType.widen)
    retval
  }

  private def createUnshiftedType()(using Context): Type = {
    originDefDef.tpe.widen
    /*
    val params = originDefDef.termParamss.head
    val paramNames = params.map(_.name)
    val paramTypes = params.map(_.tpe.widen)
    MethodType(paramNames)(
      x => paramTypes,
      x => cpsBody.originType.widen
    )
     */
  }

}

case class OpaqueAsyncLambdaTermCpsTree(
    override val origin: Tree,
    override val owner: Symbol,
    val transformedTree: Tree,
    val bodyKind: AsyncKind
) extends CpsTree {

  override def asyncKind(using Context, CpsTopLevelContext) = AsyncKind.AsyncLambda(bodyKind)

  override def normalizeAsyncKind(using Context, CpsTopLevelContext) = this

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    if (origin.tpe =:= ntpe) then this
    else typed(Typed(origin, TypeTree(ntpe)))
  }

  override def unpure(using Context, CpsTopLevelContext): Option[Tree] = None

  override def transformed(using Context, CpsTopLevelContext): Tree = transformedTree

  /** `(params) => runtimeAwait.await(f(params))`, where `f` is the value of the transformed tree (a function, which returns a
    * value in the monad). The value is computed once, before the new lambda (as the value of a function, which is not a lambda
    * literal), when it is not a reference (https://github.com/dotty-cps-async/dotty-cps-async/issues/199).
    */
  override def applyRuntimeAwait(runtimeAwait: tpd.Tree)(using Context, CpsTopLevelContext): CpsTree = {
    bodyKind match
      case AsyncKind.AsyncLambda(_) =>
        throw CpsTransformException(s"Can't apply runtime await to a function which returns a function", origin.srcPos)
      case _ =>
    val tpe = transformedTree.tpe.widen.dealias
    val shiftedMt = TransformUtil
      .methodTypeFromFunctionType(tpe, origin.srcPos)
      .getOrElse(
        throw CpsTransformException(s"Can't apply runtime await to ${tpe.show}: expected function type", origin.srcPos)
      )
    val mtRes = tctx.monadType match
      case HKTypeLambda(params, resType) => resType
      case other                         => other
    val unwrappedReturnType = shiftedMt.resType.baseType(mtRes.typeSymbol) match
      case AppliedType(base, List(arg)) => arg
      case other =>
        throw CpsTransformException(
          s"Can't apply runtime await to ${tpe.show}: can't find the value type of the result in ${tctx.monadType.show}",
          origin.srcPos
        )
    val (optValDef, fun) = transformedTree match
      case _: Ident => (None, transformedTree)
      case _ =>
        val funSym = newSymbol(owner, "asyncFun".toTermName, Flags.Synthetic, tpe, NoSymbol)
        val valDef = ValDef(funSym.asTerm, transformedTree.changeOwner(owner, funSym)).withSpan(origin.span)
        (Some(valDef), ref(funSym).withSpan(origin.span))
    val mt = MethodType(shiftedMt.paramNames)(_ => shiftedMt.paramInfos, _ => unwrappedReturnType)
    val nLambdaSym = Symbols.newAnonFun(owner, mt)
    val lambda = Closure(
      nLambdaSym,
      tss =>
        Apply(
          Apply(
            TypeApply(Select(runtimeAwait, "await".toTermName), List(TypeTree(unwrappedReturnType))),
            List(Apply(Select(fun, "apply".toTermName), tss.head))
          ),
          List(tctx.cpsNonDirectContext)
        ).withSpan(origin.span)
    )
    val tree = optValDef match
      case Some(valDef) => Block(List(valDef), lambda).withSpan(origin.span)
      case None         => lambda
    CpsTree.pure(origin, owner, tree)
  }

  override def changeOwner(newOwner: Symbol)(using Context): CpsTree = {
    copy(owner = newOwner, transformedTree = transformedTree.changeOwner(owner, newOwner))
  }

  override def withOrigin(term: tpd.Tree): CpsTree =
    copy(origin = term)

  override def show(using Context): String = {
    s"OpaqueAsyncLambdaTermCpsTree(${transformedTree.show})"
  }

  def toLambdaCpsTree(using Context, CpsTopLevelContext): LambdaCpsTree = {
    // check trivial casw where transformed tree is lambda itself
    transformedTree match
      case lambda @ Block(List(ddef: DefDef), closure: Closure) if closure.meth.symbol == ddef.symbol =>
        val Kind = CpsTransformHelper.asyncKindFromTransformedType(ddef.rhs.tpe.widen.dealias, summon[CpsTopLevelContext].monadType)
        LambdaCpsTree(origin, owner, ddef, closure.tpt.tpe, CpsTree.impure(ddef.rhs, ddef.symbol, ddef.rhs, asyncKind))
      case _ =>
        TransformUtil.methodTypeFromFunctionType(transformedTree.tpe.widen.dealias, origin.srcPos) match
          case Some(mt) =>
            val sym = Symbols.newAnonFun(owner, mt)
            val lambda = DefDef(
              sym,
              tss => {
                val nBody = Apply(
                  Select(transformedTree, "apply".toTermName),
                  tss.head
                )
                nBody
              }
            )
            val cpsBody = bodyKind match
              case AsyncKind.Sync                  => CpsTree.pure(EmptyTree, owner, lambda.rhs)
              case AsyncKind.Async(internalKind)   => CpsTree.impure(EmptyTree, owner, lambda.rhs, internalKind)
              case AsyncKind.AsyncLambda(bodyKind) => CpsTree.opaqueAsyncLambda(EmptyTree, owner, lambda.rhs, bodyKind)
            LambdaCpsTree(origin, owner, lambda, lambda.tpe.widen, cpsBody)
          case None =>
            throw CpsTransformException(s"Can't convert ${transformedTree.tpe.show} to method type", origin.srcPos)
  }

}

/** one Unit
  */
case class UnitCpsTree(override val origin: Tree, override val owner: Symbol) extends SyncCpsTree {

  override def getUnpure(using Context, CpsTopLevelContext): Tree = origin

  override def appendInBlock(next: CpsTree)(using Context, CpsTopLevelContext): CpsTree = next

  override def withOrigin(term: Tree): CpsTree =
    copy(origin = term)

  override def changeOwner(newOwner: Symbol)(using Context) =
    copy(owner = newOwner)

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    throw new CpsTransformException("UnitCpsTree.select", origin.srcPos)
  }

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    throw new CpsTransformException("UnitCpsTree.typed", origin.srcPos)
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree = {
    throw new CpsTransformException("UnitCpsTree.typeApply", origin.srcPos)
  }

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    throw new CpsTransformException("UnitCpsTree.castOriginType", origin.srcPos)
  }

  override def show(using Context): String = {
    "UnitCpsTree"
  }

}

case class BlockBoundsCpsTree(internal: CpsTree) extends CpsTree {

  override def origin = internal.origin
  override def originType(using Context) = internal.originType

  override def valueType(using Context, CpsTopLevelContext): Type =
    internal.valueType

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    copy(internal = internal.withExpectedType(expected))

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree =
    copy(internal = internal.castOriginType(ntpe))

  override def owner = internal.owner

  override def unpure(using Context, CpsTopLevelContext) = internal.unpure

  override def transformed(using Context, CpsTopLevelContext) = internal.transformed

  override def asyncKind(using Context, CpsTopLevelContext) = internal.asyncKind

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = {
    val normalizedInternal = internal.normalizeAsyncKind
    if (normalizedInternal eq internal) then this
    else BlockBoundsCpsTree(normalizedInternal)
  }

  override def withOrigin(term: Tree): CpsTree =
    BlockBoundsCpsTree(internal.withOrigin(term))

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree =
    BlockBoundsCpsTree(internal.applyRuntimeAwait(runtimeAwait))

  override def changeOwner(newOwner: Symbol)(using Context) =
    BlockBoundsCpsTree(internal.changeOwner(newOwner))

  //
  // note, that select can't be overrided, because ( Select({ statements,  x }, "&&") will create unexpected
  //  not-eta expanded tree.

  override def show(using Context): String = {
    s"BlockBoundsCpsTree(${internal.show})"
  }

}

/** @param keptType
  *   the value type, which is required where the value is used, see [[CpsTree.withExpectedType]]
  */
case class SelectTypeApplyTypedCpsTree(
    records: Seq[SelectTypeApplyTypedCpsTree.Operation],
    nested: CpsTree,
    override val origin: Tree,
    keptType: Option[Type] = None
) extends CpsTree {

  override def owner = nested.owner

  override def asyncKind(using Context, CpsTopLevelContext): AsyncKind = nested.asyncKind

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = {
    val normalizedNested = nested.normalizeAsyncKind
    if (normalizedNested eq nested) then this
    else SelectTypeApplyTypedCpsTree(records, normalizedNested, origin, keptType)
  }

  override def originType(using Context): Type =
    if (records.isEmpty) then nested.originType
    else records.last.originType

  override def valueType(using Context, CpsTopLevelContext): Type =
    keptType.getOrElse(super.valueType)

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    if (valueType <:< expected) then this
    else
      // the term, which is put into the monad: with an async `nested`, it is rebuilt on a parameter with the value type of
      // `nested` (`x.self` for `await(fa).self`, where `def self: this.type`)
      val term = nested.asyncKind match
        case AsyncKind.Sync => unpure
        case kind @ AsyncKind.Async(AsyncKind.Sync) =>
          val param = newSymbol(owner, "xSelectTypeApplyCpsTree".toTermName, Flags.EmptyFlags, nested.valueType, Symbols.NoSymbol)
          Some(prefixTerm(ref(param), kind))
        case _ => None
      if (term.exists(_.tpe <:< expected)) then copy(keptType = Some(expected))
      else this

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    if (ntpe =:= originType) then this
    else typed(Typed(EmptyTree, TypeTree(ntpe)))
  }

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    val retval = nested.asyncKind match
      case AsyncKind.Sync =>
        Apply(
          TypeApply(
            Select(tctx.cpsMonadRef, "pure".toTermName),
            List(TypeTree(valueType))
          ),
          List(prefixTerm(nested.unpure.get, AsyncKind.Sync))
        )
      case kind @ AsyncKind.Async(internalKind) =>
        internalKind match
          case AsyncKind.Sync =>
            val paramSym =
              newSymbol(owner, "xSelectTypeApplyCpsTree".toTermName, Flags.EmptyFlags, nested.valueType, Symbols.NoSymbol)
            val param = ValDef(paramSym, EmptyTree)
            val lambda = TransformUtil.makeLambda(List(param), valueType, owner, prefixTerm(ref(paramSym), kind), ctx.owner)
            val mapName = "map".toTermName
            Apply(
              Apply(
                TypeApply(
                  Select(tctx.cpsMonadRef, mapName),
                  List(TypeTree(nested.valueType), TypeTree(valueType))
                ),
                List(nested.transformed)
              ),
              List(lambda)
            ).withSpan(origin.span)
          case _ =>
            throw new CpsTransformException(
              s"SelectTypeApplyTypedCpsTree.transformed: unexpected nested internal kind:${internalKind}",
              origin.srcPos
            )
      case kind @ AsyncKind.AsyncLambda(bodyType) =>
        prefixTerm(nested.transformed, kind)
    retval
  }

  override def unpure(using Context, CpsTopLevelContext) = {
    nested.unpure map (prefixTerm(_, AsyncKind.Sync))
  }

  override def withOrigin(newOrigin: Tree) =
    copy(origin = newOrigin)

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree =
    copy(nested = nested.applyRuntimeAwait(runtimeAwait))

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree =
    copy(records = records.appended(SelectTypeApplyTypedCpsTree.OpSelect(origin)), keptType = None)

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree =
    copy(records = records.appended(SelectTypeApplyTypedCpsTree.OpTyped(origin)), keptType = None)

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree =
    copy(records = records.appended(SelectTypeApplyTypedCpsTree.OpTypeApply(origin)), keptType = None)

  override def changeOwner(newOwner: Symbol)(using Context) =
    copy(nested = nested.changeOwner(newOwner))

  private def prefixTerm(nestedTerm: Tree, kind: AsyncKind)(using Context, CpsTopLevelContext): Tree =
    records.foldLeft(nestedTerm) { (s, e) =>
      e.prefixTerm(s, kind)
    }

  override def show(using Context): String = {
    val sRecords = records.map(_.show).mkString(".")
    s"SelectTypeApplyCpsTree(${nested.show},${sRecords})"
  }

}

object SelectTypeApplyTypedCpsTree {

  sealed trait Operation {
    def prefixTerm(term: Tree, kind: AsyncKind)(using Context, CpsTopLevelContext): Tree
    def show(using Context): String
    def originType: Type
  }

  case class OpSelect(origin: Select) extends Operation {

    override def prefixTerm(term: Tree, kind: AsyncKind)(using Context, CpsTopLevelContext): Tree =
      val sym = origin.symbol
      kind match
        case AsyncKind.Sync =>
          Select(term, Types.TermRef(term.tpe, sym)).withSpan(origin.span)
        case AsyncKind.Async(internalKind) =>
          // note, that here we are in map or flatMap, so one level
          if (internalKind != AsyncKind.Sync) then
            throw CpsTransformException(s"SelectTypeApplyTypedCpsTree.OpSelect: invalid shape for select: ${kind}", origin.srcPos)
          else Select(term, Types.TermRef(term.tpe, sym)).withSpan(origin.span)
        case AsyncKind.AsyncLambda(bodyKind) =>
          //  TODO: support for predefined set of functions.
          throw CpsTransformException(s"SelectTypeApplyTypedCpsTree.OpSelect: can't select AsyncLambda", origin.srcPos)

    override def show(using Context) = {
      origin.symbol.name.toString
    }

    override def originType: Type = origin.tpe

  }

  case class OpTypeApply(origin: TypeApply) extends Operation {

    override def prefixTerm(term: Tree, kind: AsyncKind)(using Context, CpsTopLevelContext): Tree = {
      if (origin.args.isEmpty) then term
      else TypeApply(term, origin.args).withSpan(origin.span)
    }

    override def show(using Context) = {
      val targs = origin.args.map(_.show).mkString(",")
      s"typeApply[$targs]"
    }

    override def originType: Type = origin.tpe

  }

  case class OpTyped(origin: Typed) extends Operation {

    override def prefixTerm(term: Tree, kind: AsyncKind)(using Context, CpsTopLevelContext): Tree = {
      kind match {
        case AsyncKind.AsyncLambda(bodyKind) =>
          val nTpt = CpsTransformHelper.cpsTransformedType(origin.tpt.tpe, summon[CpsTopLevelContext].monadType)
          Typed(term, TypeTree(nTpt)).withSpan(origin.span)
        case _ =>
          Typed(term, origin.tpt).withSpan(origin.span)
      }
    }

    override def show(using Context) = {
      s"typed[${origin.tpt.show}]"
    }

    override def originType: Type = origin.tpt.tpe

  }

}

//
//  disabled,  will be removed if we will not discover need in
//   walking into Inlined parts and opaqueAsyncLambda will be enoughf.
case class InlinedCpsTreeDisabled(
    override val origin: Inlined,
    override val owner: Symbol,
    bindings: List[MemberDef], // transformed bindings.
    expansion: CpsTree
) extends CpsTree {

  override def asyncKind(using Context, CpsTopLevelContext) = expansion.asyncKind

  override def normalizeAsyncKind(using Context, CpsTopLevelContext) = {
    val nExpansion = expansion.normalizeAsyncKind
    if (nExpansion eq expansion) {
      this
    } else {
      copy(expansion = nExpansion)
    }
  }

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext) = ???

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    expansion.asyncKind match {
      case AsyncKind.Sync =>
        if (isOriginEqSync) {
          origin
        } else {
          val nExpansion = expansion.changeOwner(owner).unpure.get
          CpsTree.pure(origin, owner, Inlined(origin.call, bindings, nExpansion).withSpan(origin.span)).transformed
        }
      case AsyncKind.Async(nested) =>
        val nExpansion = expansion.changeOwner(owner).transformed
        CpsTree.impure(origin, owner, Inlined(origin.call, bindings, nExpansion).withSpan(origin.span), nested).transformed
      case AsyncKind.AsyncLambda(bodyKind) =>
        val nExpansion = expansion.changeOwner(owner).transformed
        Inlined(origin.call, bindings, nExpansion).withSpan(origin.span)
    }
  }

  override def unpure(using Context, CpsTopLevelContext) = {
    val retval = expansion.changeOwner(owner).unpure.map { e =>
      Inlined(origin.call, bindings, e).withSpan(origin.span)
    }
    retval
  }

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree = {
    val nExpansion = expansion.applyRuntimeAwait(runtimeAwait)
    nExpansion.asyncKind match {
      case AsyncKind.Sync =>
        CpsTree.pure(origin, owner, Inlined(origin.call, bindings, nExpansion.unpure.get).withSpan(origin.span))
      case AsyncKind.Async(nested) =>
        // impossible (or applying was failed)
        CpsTree.impure(origin, owner, Inlined(origin.call, bindings, nExpansion.transformed).withSpan(origin.span), nested)
      case AsyncKind.AsyncLambda(bodyKind) =>
        // impossible case, because applyRuntimeAwait should elimintate all AsyncLambda
        throw CpsTransformException(s"impossible case: AsyncLambda kind after applyRuntimeAwait", origin.srcPos)
    }
  }

  override def changeOwner(newOwner: Symbol)(using Context) =
    copy(owner = newOwner, expansion = expansion.changeOwner(newOwner))

  override def withOrigin(term: Tree): CpsTree =
    copy(origin = term.asInstanceOf[Inlined])

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    copy(expansion = expansion.select(origin))
  }

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    copy(expansion = expansion.typed(origin))
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree = {
    copy(expansion = expansion.typeApply(origin))
  }

  override def show(using Context): String = {
    s"InlinedCpsTree(${bindings.map(_.show).mkString(",")}, ${expansion.show})"
  }

}

object InlinedCpsTree {

  case class TransformedBindingsResult(
      newBindings: List[MemberDef],
      substitutions: Map[Symbol, Tree]
  )

}

/** Definition cps tree, Can be only in block and can't be last in block. (TODO: checked by BlockBoundsCpsTree)
  * @param origin
  * @param changed
  */
case class MemberDefCpsTree(override val origin: Tree, override val owner: Symbol, definition: MemberDef) extends CpsTree {

  override def asyncKind(using Context, CpsTopLevelContext) = AsyncKind.Sync

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = this

  override def withOrigin(term: Tree): CpsTree = copy(origin = term)

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    definition
  }

  override def unpure(using Context, CpsTopLevelContext) = {
    Some(definition)
  }

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext): CpsTree = {
    throw CpsTransformException(s"MemberDefCpsTree  can't be in position which require cast", origin.srcPos)
  }

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree = this

  override def show(using Context): String = origin.show

  override def changeOwner(newOwner: Symbol)(using Context): CpsTree =
    copy(owner = newOwner, definition = definition.changeOwner(owner, newOwner))

}

case class CallChainSubstCpsTree(override val origin: Tree, override val owner: Symbol, call: CpsTree) extends CpsTree {

  call match
    case CallChainSubstCpsTree(_, _, _) =>
      throw CpsTransformException(s"CallChainSubstCpsTree can't be in position which require CallChainCpsTree", origin.srcPos)
    case _ =>

  override def asyncKind(using Context, CpsTopLevelContext) = finishChain().asyncKind

  override def normalizeAsyncKind(using Context, CpsTopLevelContext): CpsTree = this

  override def withOrigin(term: Tree): CpsTree = copy(origin = term)

  override def castOriginType(ntpe: Type)(using Context, CpsTopLevelContext) = {
    finishChain().castOriginType(ntpe)
  }

  override def valueType(using Context, CpsTopLevelContext): Type =
    finishChain().valueType

  override def withExpectedType(expected: Type)(using Context, CpsTopLevelContext): CpsTree =
    finishChain().withExpectedType(expected)

  override def transformed(using Context, CpsTopLevelContext): Tree = {
    finishChain().transformed
  }

  override def unpure(using Context, CpsTopLevelContext): Option[Tree] = {
    finishChain().unpure
  }

  override def applyRuntimeAwait(runtimeAwait: Tree)(using Context, CpsTopLevelContext): CpsTree = this

  override def show(using Context): String = s"CallChainCpsTree(${call.show})"

  override def changeOwner(newOwner: Symbol)(using Context): CpsTree =
    copy(owner = newOwner, call = call.changeOwner(newOwner))

  override def select(origin: Select)(using Context, CpsTopLevelContext): CpsTree = {
    CallChainSubstCpsTree(origin, owner, call.select(origin))
    // PureCpsTree(origin,owner,Select(call,origin.name).withSpan(origin.span))
    // throw CpsTransformException(s"impossible case: select after CallChainSubstCpsTree", origin.srcPos)
  }

  override def typed(origin: Typed)(using Context, CpsTopLevelContext): CpsTree = {
    CallChainSubstCpsTree(origin, owner, call.typed(origin))
  }

  override def typeApply(origin: TypeApply)(using Context, CpsTopLevelContext): CpsTree = {
    CallChainSubstCpsTree(origin, owner, call.typeApply(origin))
    // throw CpsTransformException(s"impossible case: typeApply after CallChainSubstCpsTree", origin.srcPos)
  }

  def finishChain()(using Context, CpsTopLevelContext): CpsTree = {
    val finishChainSelect = call.select(Select(call.origin, "_finishChain".toTermName))
    val finishChainType = finishChainSelect.originType.widen
    if (finishChainType <:< defn.NothingType) then
      throw CpsTransformException(s"This chain call not support finish", finishChainSelect.origin.srcPos)
    else if (finishChainType.baseType(summon[CpsTopLevelContext].monadType.typeSymbol) != NoType) then
      finishChainSelect.asyncKind match
        case AsyncKind.Sync =>
          CpsTree.impure(origin, owner, finishChainSelect.unpure.get, AsyncKind.Sync)
        case AsyncKind.Async(internalKind) =>
          val nSymbol = Symbols.newSymbol(owner, "x".toTermName, Flags.EmptyFlags, finishChainType, Symbols.NoSymbol)
          val nValDef = ValDef(nSymbol, EmptyTree)
          val nValRef = ref(nValDef.symbol)
          FlatMapCpsTree(
            origin,
            owner,
            finishChainSelect,
            FlatMapCpsTreeArgument(Some(nValDef), CpsTree.impure(origin, owner, nValRef, internalKind))
          )
        case AsyncKind.AsyncLambda(bodyKind) =>
          throw CpsTransformException(s"impossible case: finishChainType is Lambda", finishChainSelect.origin.srcPos)
    else if (finishChainType.baseType(Symbols.requiredClass("cps.runtime.CpsCallChainSubstAsyncShift")) != NoType) then
      CallChainSubstCpsTree(origin, owner, finishChainSelect)
    else finishChainSelect
  }

}
