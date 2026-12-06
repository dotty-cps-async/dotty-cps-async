package cps.macros.forest

import scala.quoted.*

import cps.*
import cps.macros.*
import cps.macros.common.*
import cps.macros.misc.*
import cps.macros.forest.application.ApplicationShiftType

trait LambdaTreeTransform[F[_], CT, CC <: CpsMonadContext[F]]:

  thisScope: TreeTransformScope[F, CT, CC] =>

  import quotes.reflect._

  // case lambdaTree @ Lambda(params,body)
  def runLambda(lambdaTerm: Term, params: List[ValDef], body: Term)(owner: Symbol): CpsTree =
    if (cpsCtx.flags.debugLevel >= 10)
      cpsCtx.log(s"runLambda, lambda=${safeShow(lambdaTerm)}")
      cpsCtx.log(s"runLambda, body=${safeShow(body)}")
    // TODO:  push cpsCtx is this is context function.
    val bodyOwner = TransformUtil.lambdaBodyOwner(lambdaTerm)
    if (bodyOwner == Symbol.noSymbol) {
      throw MacroError("Can't determinate body owner", lambdaTerm.asExpr)
    }
    // the declared result type of the lambda is expected (#177)
    val cpsBody = runRoot(body, expectedType = TransformUtil.lambdaResultType(lambdaTerm))(bodyOwner)
    val retval = if (cpsBody.isAsync) {
      // in general, shifted lambda
      if (cpsCtx.flags.allowShiftedLambda) then AsyncLambdaCpsTree(owner, lambdaTerm, params, cpsBody, lambdaTerm.tpe)
      else throw MacroError("await inside lambda functions without enclosing async block", lambdaTerm.asExpr)
    } else if (cpsBody.isChanged) {
      val changedBody = cpsBody.syncOrigin.get
      // keep context function as context function (async block is a context lambda, see TransformUtil.contextLambdaAsFunction)
      val methodKind = if (lambdaTerm.tpe.isContextFunctionType) MethodTypeKind.Contextual else MethodTypeKind.Plain
      // a SAM type (also a partial function) keeps the closure type and the result type of its method
      val closureType = TransformUtil.lambdaClosureType(lambdaTerm)
      // the declared result type is kept (it can be a literal type or `this.type`: `val f: Int => "a"`)
      val resultType = TransformUtil.lambdaResultType(lambdaTerm).getOrElse(changedBody.tpe.widen)
      val mt = TransformUtil.lambdaMethodType(methodKind, params, resultType)
      val lambda = Lambda(
        owner,
        mt,
        (owner, args) => TransformUtil.substituteLambdaParams(params, args, changedBody, owner)
      )
      val newLambda = closureType match
        case Some((tpe, _)) => TransformUtil.withClosureType(lambda, tpe)
        case None           => lambda
      CpsTree.pure(owner, newLambda, true)
    } else {
      CpsTree.pure(owner, lambdaTerm)
    }
    retval

  /** method type for (p1 ... pn) => F[otpe]: literal types and `this.type` of `otpe` are kept (`map["a"]`, #177)
    */
  def cpsShiftedMethodType(paramNames: List[String], paramTypes: List[TypeRepr], otpe: TypeRepr): MethodType =
    MethodType(paramNames)(_ => paramTypes, _ => TypeRepr.of[F].appliedTo(TransformUtil.veryWiden(otpe, widenLiterals = false)))

object LambdaTreeTransform:

  def run[F[_]: Type, T: Type, C <: CpsMonadContext[F]: Type](using
      qctx1: Quotes
  )(
      cpsCtx1: TransformationContext[F, T, C],
      lambdaTerm: qctx1.reflect.Term,
      params: List[qctx1.reflect.ValDef],
      expr: qctx1.reflect.Term
  ): CpsExpr[F, T] = {

    val tmpFType = summon[Type[F]]
    val tmpCTType = summon[Type[T]]
    val tmpCCType = summon[Type[C]]
    class Bridge(tc: TransformationContext[F, T, C])
        extends TreeTransformScope[F, T, C]
        with TreeTransformScopeInstance[F, T, C](tc) {

      implicit val fType: quoted.Type[F] = tmpFType
      implicit val ctType: quoted.Type[T] = tmpCTType
      implicit val ccType: quoted.Type[C] = tmpCCType

      def bridge(): CpsExpr[F, T] =
        val origin = lambdaTerm.asInstanceOf[quotes.reflect.Term]
        val xparams = params.asInstanceOf[List[quotes.reflect.ValDef]]
        val xexpr = expr.asInstanceOf[quotes.reflect.Term]
        runLambda(origin, xparams, xexpr)(quotes.reflect.Symbol.spliceOwner).toResult[T]

    }
    (new Bridge(cpsCtx1)).bridge()
  }
