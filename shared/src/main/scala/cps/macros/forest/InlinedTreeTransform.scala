// CPS Transform for tasty inlined
// (C) Ruslan Shevchenko <ruslan@shevchenko.kiev.ua>, 2019, 2020, 2021, 2022, 2023
package cps.macros.forest

import scala.quoted.*
import cps.*
import cps.macros.*
import cps.macros.common.*
import cps.macros.misc.*

import scala.collection.immutable.HashMap
import scala.util.control.NonFatal

trait InlinedTreeTransform[F[_], CT, CC <: CpsMonadContext[F]]:

  thisTreeTransform: TreeTransformScope[F, CT, CC] =>

  import qctx.reflect._

  sealed trait InlinedBindingRecord

  /** The proxy of a function with a changed right part. `byName`: `newSym` is a def (the proxy of a by-name parameter, which
    * is evaluated at each reference), otherwise a val. `newResultType`: the result type of the original function.
    */
  case class InlinedFunBindingRecord(
      newSym: Symbol,
      cpsTree: CpsTree,
      oldRhs: Term,
      newResultType: TypeRepr,
      byName: Boolean = false
  ) extends InlinedBindingRecord

  case class InlinedValBindingRecord(newSym: Symbol, cpsTree: CpsTree, oldValDef: ValDef) extends InlinedBindingRecord

  case class InlineCpsDirectBindingRecord(newSym: Symbol, oldValDef: ValDef) extends InlinedBindingRecord

  /** The proxy of a by-name parameter (`def x$proxy1: T = <arg>`) with a changed right part: the argument is evaluated at
    * each reference, so when it is async, each reference is `await(newSym)` (#188).
    */
  case class InlinedDefBindingRecord(newSym: Symbol, cpsTree: CpsTree, oldDefDef: DefDef) extends InlinedBindingRecord

  /** @param newBindings
    *   the new bindings, in the reverse order
    * @param awaitedRhs
    *   the right part of an async binding (of a value parameter), by the symbol of its val in `newBindings`: the val has no
    *   right part, the right part is awaited into it (or without a val, when the body does not use it)
    */
  case class InlinedBindingsRecord(
      changes: HashMap[Symbol, InlinedBindingRecord],
      newBindings: List[Definition],
      awaitedRhs: HashMap[Symbol, CpsTree]
  )

  /** @param inlined
    *   the inlined term. Its bindings can be owned by another symbol than `owner` (`InlinedTreeTransform.run` passes the
    *   splice owner; the right part of a binding of an outer inlined term is transformed with the owner of that term, not with
    *   the binding): then the term is moved to `owner` (with new symbols of the bindings), for which the new trees are built.
    *   The bindings after an async binding are put into one block with the transformed body (#229), and `changeOwner` of a
    *   single definition does not change its owner.
    */
  def runInlined(inlined: Inlined, expectedType: Option[TypeRepr], asExpected: Boolean = false)(owner: Symbol): CpsTree =
    val origin = if (inlined.bindings.forall(_.symbol.owner == owner)) then inlined else inlined.changeOwner(owner)
    if (cpsCtx.flags.debugLevel >= 15) then cpsCtx.log(s"Inlined, origin=${safeShow(origin)}")
    val monad = cpsCtx.monad.asTerm
    val s0 = InlinedBindingsRecord(HashMap.empty, List.empty, HashMap.empty)
    val funValDefs = origin.bindings.zipWithIndex.foldLeft(s0) { (s, xi) =>
      val (x, i) = xi
      var debug = false
      // a binding of a lambda: a val proxy, or the def proxy of a by-name parameter, which becomes a val when the lambda
      // is changed (the creation of a lambda has no effects)
      def lambdaBinding(s: InlinedBindingsRecord, vx: Definition, name: String, tpt: TypeTree, rhs: Term, lambda: Term) =
        lambda match
          case Lambda(params, body) =>
            // the declared result type of the lambda is expected (#177)
            val cpsBinding =
              runRoot(body, expectedType = TransformUtil.lambdaResultType(lambda))(TransformUtil.lambdaBodyOwner(lambda))
            val resultType = tpt.tpe match
              case AppliedType(fun, args) => args.last
              case _                      => body.tpe.widen
            if (cpsBinding.isAsync) then
              val lambdaTree = new AsyncLambdaCpsTree(owner, lambda, params, cpsBinding, resultType)
              val newSym = Symbol.newVal(owner, name, lambdaTree.rtpe, Flags.EmptyFlags, Symbol.noSymbol)
              val rLambda = lambdaTree.rLambda.changeOwner(newSym)
              val newValDef = ValDef(newSym, Some(rLambda))
              // check:
              val bindingRecord = InlinedFunBindingRecord(newSym, lambdaTree, rhs, resultType)
              s.copy(
                changes = s.changes.updated(vx.symbol, bindingRecord),
                newBindings = newValDef :: s.newBindings
              )
            else if (cpsBinding.isChanged) then
              val newSym = Symbol.newVal(owner, name, tpt.tpe, Flags.EmptyFlags, Symbol.noSymbol)
              // the proxy of a context function parameter (`g: Int ?=> Int`) stays a context function
              val methodKind = if (tpt.tpe.isContextFunctionType) MethodTypeKind.Contextual else MethodTypeKind.Plain
              val mt = TransformUtil.lambdaMethodType(methodKind, params, resultType)
              val newValDef = ValDef(
                newSym,
                cpsBinding.syncOrigin.map(body =>
                  Lambda(
                    newSym,
                    mt,
                    (owner, args) => TransformUtil.substituteLambdaParams(params, args, body, owner)
                  )
                )
              )
              val bindingRecord = InlinedFunBindingRecord(newSym, CpsTree.pure(newSym, newValDef.rhs.get), rhs, resultType)
              s.copy(
                changes = s.changes.updated(vx.symbol, bindingRecord),
                newBindings = newValDef :: s.newBindings
              )
            else
              // unchanged
              s.copy(newBindings = vx :: s.newBindings)
          case _ => // impossible
            s.copy(newBindings = vx :: s.newBindings)
      x match
        case vx @ ValDef(name, tpt, Some(rhs)) =>
          bareLambda(rhs) match
            case Some(lambda) =>
              lambdaBinding(s, vx, name, tpt, rhs, lambda)
            case None =>
              rhs match
                case Apply(TypeApply(fn, List(tf, tg)), List(fctx, fgincl))
                    if (fn.symbol == Symbol.requiredMethod("cps.CpsDirect.byInclusion")) =>
                  // TODO:  test-case.  looks like inline extensions are not inlined
                  ???
                case _ =>
                  val cpsRhs =
                    try {
                      runRoot(rhs, expectedType = Some(tpt.tpe))(owner)
                    } catch {
                      case ex: MacroError =>
                        report.warning(
                          s"error during transformation of valdef in inline, tpt=${tpt.show}\n, rhs=${rhs.show}\n, ex=${ex}",
                          posExprs(rhs)
                        )
                        throw ex
                    }
                  cpsRhs.syncOrigin match
                    case None =>
                      val newName = if (debug) name + "DEBUG" else name
                      if (cpsRhs.isLambda) {
                        // bug in dotty
                        // val newSym = Symbol.newVal(Symbol.spliceOwner, newName, cpsRhs.rtpe,  vx.symbol.flags, Symbol.noSymbol)
                        val newSym = Symbol.newVal(owner, newName, cpsRhs.rtpe, Flags.EmptyFlags, Symbol.noSymbol)
                        val newValDef = ValDef(newSym, Some(cpsRhs.transformed.changeOwner(newSym)))
                        val resType = proxyAsyncLambda(cpsRhs) match
                          case Some(lambdaTree) => proxyLambdaResultType(tpt, lambdaTree)
                          case None             => TypeRepr.of[F].appliedTo(cpsRhs.otpe.widen)
                        val bindingRecord = InlinedFunBindingRecord(newSym, cpsRhs, rhs, resType)
                        s.copy(newBindings = newValDef :: s.newBindings, changes = s.changes.updated(vx.symbol, bindingRecord))
                      } else {
                        // the argument is awaited into the val, before the next bindings (#229); the val is built only when
                        // the body uses it, an unused argument is awaited without a val (`discardValueThen`)
                        // bug in dotty.
                        //  TODO: find what flaga symbol have now and reproduce with minimal example
                        // val awaitValSym = Symbol.newVal(owner, newName, tpt.tpe, vx.symbol.flags, Symbol.noSymbol)
                        // synthetic, as an inline proxy (`newVal` does not accept `InlineProxy`)
                        val awaitValSym = Symbol.newVal(owner, newName, tpt.tpe, Flags.Synthetic, Symbol.noSymbol)
                        val bindingRecord = InlinedValBindingRecord(awaitValSym, cpsRhs, vx)
                        s.copy(
                          newBindings = ValDef(awaitValSym, None) :: s.newBindings,
                          changes = s.changes.updated(vx.symbol, bindingRecord),
                          awaitedRhs = s.awaitedRhs.updated(awaitValSym, cpsRhs)
                        )
                      }
                    case Some(term) =>
                      if (cpsRhs.isChanged) {
                        //  buf in dotty ?
                        //    TODO: uncomment and debug to submit
                        // val newSym = Symbol.newVal(Symbol.spliceOwner, name, vx.tpt.tpe,  vx.symbol.flags, Symbol.noSymbol)
                        val newSym = Symbol.newVal(owner, name, vx.tpt.tpe, Flags.EmptyFlags, Symbol.noSymbol)
                        val newValDef = ValDef(newSym, Some(term.changeOwner(newSym)))
                        val bindingRecord = InlinedValBindingRecord(newSym, cpsRhs, vx)
                        s.copy(newBindings = newValDef :: s.newBindings, changes = s.changes.updated(vx.symbol, bindingRecord))
                      } else {
                        s.copy(newBindings = vx :: s.newBindings)
                      }
        case dx @ DefDef(name, Nil, tpt, Some(rhs)) =>
          // the proxy of a by-name parameter
          bareLambda(rhs) match
            case Some(lambda) =>
              lambdaBinding(s, dx, name, tpt, rhs, lambda)
            case None =>
              val cpsRhs = runRoot(rhs, expectedType = Some(tpt.tpe))(dx.symbol)
              def changedDef(rhsType: TypeRepr, newRhs: Term) =
                val newSym = Symbol.newMethod(owner, name, ByNameType(rhsType), Flags.EmptyFlags, Symbol.noSymbol)
                val newDefDef = DefDef(newSym, _ => Some(newRhs.changeOwner(newSym)))
                s.copy(
                  newBindings = newDefDef :: s.newBindings,
                  changes = s.changes.updated(dx.symbol, InlinedDefBindingRecord(newSym, cpsRhs, dx))
                )
              cpsRhs.syncOrigin match
                case None =>
                  if (cpsRhs.isLambda) then
                    proxyAsyncLambda(cpsRhs) match
                      case Some(lambdaTree) =>
                        // the call of an inline method, which returns an async lambda: its bindings are evaluated at each
                        // reference, so the new proxy is a def of the shifted lambda (#191)
                        val newSym = Symbol.newMethod(owner, name, ByNameType(cpsRhs.rtpe), Flags.EmptyFlags, Symbol.noSymbol)
                        val newDefDef = DefDef(newSym, _ => Some(cpsRhs.transformed.changeOwner(newSym)))
                        val bindingRecord =
                          InlinedFunBindingRecord(newSym, cpsRhs, rhs, proxyLambdaResultType(tpt, lambdaTree), byName = true)
                        s.copy(
                          newBindings = newDefDef :: s.newBindings,
                          changes = s.changes.updated(dx.symbol, bindingRecord)
                        )
                      case None =>
                        throw MacroError(
                          "async function, which is not a lambda, in a by-name argument of an inline method is not supported",
                          posExprs(rhs)
                        )
                  else changedDef(cpsRhs.rtpe, cpsRhs.transformed)
                case Some(term) =>
                  if (cpsRhs.isChanged) then changedDef(tpt.tpe, term)
                  else s.copy(newBindings = dx :: s.newBindings)
        case nonValDef =>
          s.copy(newBindings = x :: s.newBindings)
    }
    var usedAwaitVals = Set.empty[Symbol]
    val body =
      if (!funValDefs.changes.isEmpty) {
        val transformer = new PatternAwareTreeMap {

          override def transformTerm(term: Term)(owner: Symbol): Term =
            try transformTermInternal(term)(owner)
            catch
              case ex: MacroError =>
                if (cpsCtx.flags.debugLevel > 0) then report.warning(s"failed term: ${term}")
                throw ex

          /** A reference to the proxy of a changed function: the inliner puts references to proxies into
            * `Inlined(None, Nil, proxy)`.
            */
          object FunProxyRef:
            def unapply(term: Term): Option[InlinedFunBindingRecord] =
              term match
                case Inlined(None, Nil, expr) => unapply(expr)
                case Ident(_) =>
                  funValDefs.changes.get(term.symbol) match
                    case Some(binding: InlinedFunBindingRecord) => Some(binding)
                    case _                                      => None
                case _ => None

          def asyncNonLambdaProxyError(binding: InlinedFunBindingRecord): MacroError =
            MacroError(
              "async function, which is not a lambda, in an inline proxy is not supported",
              posExprs(binding.oldRhs)
            )

          /** `proxy.apply(args)` with the transformed proxy: `await(proxy.apply(args))` for an async lambda. */
          def applyFunProxy(binding: InlinedFunBindingRecord, newFun: Term, args: List[Term])(owner: Symbol): Term =
            val newArgs = args.map(a => this.transformTerm(a)(owner))
            val changed = Apply(newFun, newArgs)
            proxyAsyncLambda(binding.cpsTree) match
              case Some(lambdaTree) => generateAwaitFor(changed, lambdaTree.shiftedResultTypeFor(newArgs))
              case None =>
                if binding.cpsTree.isAsync then throw asyncNonLambdaProxyError(binding)
                else changed

          def transformTermInternal(term: Term)(owner: Symbol): Term =
            // TODO: implements other methods then apply, i.e. anThen, compose, etc
            term match
              case Apply(TypeApply(Select(FunProxyRef(binding), "apply"), targs), args) =>
                applyFunProxy(binding, TypeApply(Select.unique(Ref(binding.newSym), "apply"), targs), args)(owner)
              case Apply(Select(FunProxyRef(binding), "apply"), args) =>
                applyFunProxy(binding, Select.unique(Ref(binding.newSym), "apply"), args)(owner)
              case obj @ Ident(name) =>
                funValDefs.changes.get(obj.symbol) match
                  case Some(vbinding) =>
                    vbinding match
                      case binding: InlinedFunBindingRecord =>
                        proxyAsyncLambda(binding.cpsTree) match
                          case Some(lambdaTree) =>
                            // the proxy as a function value: `(x1, ... xN) => await(proxy.apply(x1, ... xN))`
                            if binding.byName then
                              // the def should be evaluated once for this reference, not at each call of the function:
                              // `{ val f = proxy; (x1, ... xN) => await(f.apply(x1, ... xN)) }`, a block with an async
                              // lambda as the result, is not supported as a value
                              throw MacroError(
                                "async lambda, which is the result of an inline call in a by-name argument of an inline method, " +
                                  "can be only applied, not used as a function value",
                                posExprs(binding.oldRhs)
                              )
                            val mt =
                              TransformUtil.lambdaMethodType(MethodTypeKind.Plain, lambdaTree.params, binding.newResultType)
                            Lambda(
                              owner,
                              mt,
                              (_, args) =>
                                val argTerms = args.map(_.asInstanceOf[Term])
                                generateAwaitFor(
                                  Apply(Select.unique(Ref(binding.newSym), "apply"), argTerms),
                                  lambdaTree.shiftedResultTypeFor(argTerms)
                                )
                            )
                          case None =>
                            if binding.cpsTree.isAsync then throw asyncNonLambdaProxyError(binding)
                            else Ref(binding.newSym)
                      case binding: InlinedValBindingRecord =>
                        usedAwaitVals = usedAwaitVals + binding.newSym
                        Ref(binding.newSym)
                      case binding: InlineCpsDirectBindingRecord =>
                        Ref(binding.newSym)
                      case binding: InlinedDefBindingRecord =>
                        if binding.cpsTree.isAsync then generateAwaitFor(Ref(binding.newSym), binding.cpsTree.otpe)
                        else Ref(binding.newSym)
                  case None =>
                    super.transformTerm(term)(owner)
              case _ =>
                super.transformTerm(term)(owner)
        }
        val newRefsBody = transformer.transformTerm(origin.body)(owner)
        // the transformer replaces the references to the binding of a changed value, but types in the body can refer to it
        // too: `val t: Runner_this.ctx.T` from the body of an inline method of `class Runner(val ctx: Ctx)` called on
        // `new Runner(await(...))`, which is awaited into a new val (#246). They are substituted with `changeSymsInTerm`, which
        // gives new symbols to the local definitions with such types.
        val valSubst: Map[Symbol, Tree] = funValDefs.changes.collect {
          case (oldSym, InlinedValBindingRecord(newSym, _, _)) => oldSym -> Ref(newSym)
        }
        if (valSubst.isEmpty) then newRefsBody else TransformUtil.changeSymsInTerm(valSubst, newRefsBody, owner)
      } else {
        origin.body
      }
    // the val of an awaited binding, which the body refers to only in types (`val o: Option[Runner_this.ctx.T] = None`), is
    // defined too (#246)
    val awaitValsNotReferred = funValDefs.awaitedRhs.keySet.diff(usedAwaitVals)
    if (awaitValsNotReferred.nonEmpty) then
      usedAwaitVals = usedAwaitVals ++ TransformUtil.symsReferredInTypes(body, awaitValsNotReferred)

    if (cpsCtx.flags.debugLevel >= 15) then
      try cpsCtx.log(s"runInline, body=${body.show}")
      catch
        case NonFatal(ex) =>
          cpsCtx.log(s"runInline, body=<<exception during show>>")
          ex.printStackTrace()
          cpsCtx.log(s"runInline, body tree = ${body}")
      cpsCtx.log(s"runInline, newBindings=${funValDefs.newBindings.map(TransformUtil.safeShow(_)).mkString("\n")}")
      funValDefs.changes.foreach { b =>
        cpsCtx.log(s"fubValDef changes binding: ${b}")
      }
    val cpsBodyOfNewBindings = runRoot(body, expectedType = expectedType, asExpected = asExpected)(owner)
    // when a binding is changed, the inlined term is changed: a sync body, which is not changed by its own transformation, is
    // marked as changed, so the term is built from the new bindings and `body`, not kept as `origin` (#228)
    val cpsBody =
      if (funValDefs.changes.nonEmpty && !cpsBodyOfNewBindings.isChanged) then
        cpsBodyOfNewBindings.syncOrigin match
          case Some(syncBody) => CpsTree.pure(owner, syncBody, isChanged = true)
          case None           => cpsBodyOfNewBindings
      else cpsBodyOfNewBindings
    if (cpsCtx.flags.debugLevel >= 15) then cpsCtx.log(s"runInline, cpsBody=${cpsBody}")
    // the bindings are evaluated in their order: the ones before the first async binding stay the bindings of the inlined term,
    // each async binding is awaited before the next bindings (#229): into its val, or without a val when the body does not use
    // it (the argument is awaited also then, #228)
    val (syncBindings, nextBindings) =
      funValDefs.newBindings.reverse.span(b => !funValDefs.awaitedRhs.contains(b.symbol))
    if (nextBindings.nonEmpty && cpsBody.isLambda) then
      // the lambda would be built after the await, as a value in the monad
      throw MacroError(
        "async lambda, which is the result of an inline call, can't be built after an async argument or receiver of the call is awaited",
        posExprs(origin)
      )
    val cpsBindingsAndBody = nextBindings.foldRight(cpsBody) { (binding, next) =>
      binding match
        case awaitVal @ ValDef(_, _, _) if funValDefs.awaitedRhs.contains(awaitVal.symbol) =>
          val cpsRhs = funValDefs.awaitedRhs(awaitVal.symbol)
          if (usedAwaitVals.contains(awaitVal.symbol)) then ValCpsTree(owner, awaitVal, cpsRhs, next)
          else discardValueThen(owner, cpsRhs, next)
        case other =>
          PureCpsTree(owner, other).appendFinal(next)
    }
    if (origin.bindings.isEmpty) then cpsBody
    else InlinedCpsTree(owner, origin, syncBindings, cpsBindingsAndBody)

  /** `cpsRhs` (async), whose value is not used, then `next`: `map` / `flatMap` with a lambda, which discards the value. The
    * parameter of the lambda is a given: `-Wunused` would report an unused explicit parameter (also a parameter bound to an unused
    * val, when the compiler folds the body to a constant: `{ val a = x; 1 }` of type `1`), as for the context parameter of
    * `async` (#143).
    */
  def discardValueThen(owner: Symbol, cpsRhs: CpsTree, next: CpsTree): CpsTree =
    val rhsType = TransformUtil.veryWiden(cpsRhs.otpe, widenLiterals = false)
    val (source, sourceType) = monadSource(cpsRhs, rhsType, cpsRhs.castOtpe(rhsType).transformed)
    val nextType = TransformUtil.veryWiden(next.otpe, widenLiterals = false)
    val (combinator, lambdaResultType, lambdaBody) = next.syncOrigin match
      case Some(syncNext) => (mapSymbol, nextType, syncNext)
      case None           => (flatMapSymbol, TypeRepr.of[F].appliedTo(nextType), next.transformed)
    val lambda = TransformUtil.contextLambdaAsFunction(owner, "x", sourceType, lambdaResultType)((lambdaOwner, _) =>
      lambdaBody.changeOwner(lambdaOwner)
    )
    val term = cpsCtx.monad.asTerm
      .select(combinator)
      .appliedToTypes(List(sourceType, nextType))
      .appliedToArgss(List(List(source.changeOwner(owner)), List(lambda)))
    AwaitSyncCpsTree(owner, term, nextType)

  /** The lambda, which is `term` itself or is in wrappers without definitions (a block without statements, an inlined term
    * without bindings): the proxy with `term` as the right part can be built from the lambda alone. A lambda in an inlined
    * term with bindings (the call of an inline method, which returns a lambda) is not bare: the lambda refers to the bindings,
    * which can be async, so the inlined term is transformed as a whole, and the lambda is found in the result by
    * [[proxyAsyncLambda]] (#191).
    */
  def bareLambda(term: Term): Option[Term] =
    term match
      case Block(List(), expr)       => bareLambda(expr)
      case lt @ Lambda(params, body) => Some(lt)
      case Inlined(call, Nil, body)  => bareLambda(body)
      case _                         => None

  /** The async lambda, which is the value of a proxy: the lambda itself, or the result of an inlined term (the call of an
    * inline method, which returns a lambda), whose bindings are evaluated before the lambda (#191).
    */
  def proxyAsyncLambda(cpsTree: CpsTree): Option[AsyncLambdaCpsTree] =
    cpsTree match
      case lambdaTree: AsyncLambdaCpsTree  => Some(lambdaTree)
      case InlinedCpsTree(_, _, _, nested) => proxyAsyncLambda(nested)
      case _                               => None

  /** The result type of the function of a proxy with the declared type `tpt`, which is `lambdaTree`. */
  def proxyLambdaResultType(tpt: TypeTree, lambdaTree: AsyncLambdaCpsTree): TypeRepr =
    tpt.tpe match
      case AppliedType(_, args) => args.last
      case _ =>
        TransformUtil.lambdaResultType(lambdaTree.originLambda).getOrElse(lambdaTree.body.otpe.widen)

  def generateAwaitFor(term: Term, tpe: TypeRepr): Term =
    val monad = cpsCtx.monad.asTerm
    val monadContext = cpsCtx.monadContext.asTerm
    val identityConversion = '{ CpsMonadConversion.identityConversion[F] }.asTerm
    Apply(
      Apply(
        TypeApply(
          Ref(awaitSymbol),
          List(Inferred(TypeRepr.of[F]), Inferred(tpe), Inferred(TypeRepr.of[F]))
        ),
        List(term)
      ),
      List(monadContext, identityConversion)
    )

object InlinedTreeTransform:

  def run[F[_]: Type, T: Type, C <: CpsMonadContext[F]: Type](using
      qctx1: Quotes
  )(cpsCtx1: TransformationContext[F, T, C], inlinedTerm: qctx1.reflect.Inlined): CpsExpr[F, T] = {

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
        val origin = inlinedTerm.asInstanceOf[quotes.reflect.Inlined]
        runInlined(origin, Some(qctx.reflect.TypeRepr.of[T]))(qctx.reflect.Symbol.spliceOwner).toResult[T]

    }
    (new Bridge(cpsCtx1)).bridge()
  }
