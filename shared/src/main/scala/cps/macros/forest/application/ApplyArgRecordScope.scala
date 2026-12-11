package cps.macros.forest.application

import scala.quoted.*
import scala.collection.immutable.Queue
import cps.*
import cps.macros.*
import cps.macros.common.*
import cps.macros.forest.*
import cps.macros.misc.*

trait ApplyArgRecordScope[F[_], CT, CC <: CpsMonadContext[F]]:

  thisTreeTransform: TreeTransformScope[F, CT, CC] =>

  import qctx.reflect._

  case class ApplyArgsSummaryPropertiesStep1(
      size: Int,
      hasAsync: Boolean,
      hasShiftedLambda: Boolean,
      shouldBeChangedSync: Boolean,
      cpsDirectArg: Option[Term]
  ):

    def merge(other: ApplyArgRecord): ApplyArgsSummaryPropertiesStep1 =
      ApplyArgsSummaryPropertiesStep1(
        size + 1,
        hasAsync || other.isAsync,
        hasShiftedLambda || other.hasShiftedLambda,
        shouldBeChangedSync || other.shouldBeChangedSync,
        if (cpsDirectArg.isEmpty) then if (other.isCpsDirect) then Some(other.term) else None
        else cpsDirectArg
      )

    def mergeArgsList(argsList: ApplyArgsList): ApplyArgsSummaryPropertiesStep1 = {
      argsList match {
        case ApplyTermArgsList(t, seq) =>
          seq.foldLeft(this)((s, e) => s.merge(e))
        case ApplyTypeArgsList(originTypeAplly) => this
      }

    }

    def mergeSeqSeq(seqSeq: Seq[ApplyArgsList]): ApplyArgsSummaryPropertiesStep1 =
      seqSeq.foldLeft(this)((s, e) => s.mergeArgsList(e))

  object ApplyArgsSummaryPropertiesStep1:

    def mergeSeqSeq(args: Seq[ApplyArgsList]): ApplyArgsSummaryPropertiesStep1 =
      val zero = ApplyArgsSummaryPropertiesStep1(0, false, false, false, None)
      zero.mergeSeqSeq(args)

  case class ApplyArgsSummaryProperties(
      step1: ApplyArgsSummaryPropertiesStep1,
      usePrepend: Boolean
  ):

    def hasAsync: Boolean = step1.hasAsync
    def hasShiftedLambda: Boolean = step1.hasShiftedLambda
    def shouldBeChangedSync: Boolean = step1.shouldBeChangedSync
    def cpsDirectArg: Option[Term] = step1.cpsDirectArg

    def mergeStep2SeqSeq(seqSeq: Seq[ApplyArgsList]): ApplyArgsSummaryProperties =
      seqSeq.foldLeft(this)((s, e) => s.mergeStep2Seq(e))

    def mergeStep2Seq(args: ApplyArgsList): ApplyArgsSummaryProperties = {
      args match {
        case ApplyTermArgsList(t, seq) =>
          seq.foldLeft(this)((s, e) => s.mergeStep2(e))
        case ApplyTypeArgsList(originTypeAplly) =>
          // no args, nothing to do
          this
      }
    }

    def mergeStep2(r: ApplyArgRecord): ApplyArgsSummaryProperties =
      ApplyArgsSummaryProperties(step1 = step1, usePrepend = usePrepend || r.usePrepend(step1.hasAsync))

  object ApplyArgsSummaryProperties:

    def mergeSeqSeq(seqSeq: Seq[ApplyArgsList]): ApplyArgsSummaryProperties =
      val step1 = ApplyArgsSummaryPropertiesStep1.mergeSeqSeq(seqSeq)
      ApplyArgsSummaryProperties(step1, false).mergeStep2SeqSeq(seqSeq)

  sealed trait ApplyArgsList

  case class ApplyTermArgsList(originApply: Term, args: Seq[ApplyArgRecord]) extends ApplyArgsList
  case class ApplyTypeArgsList(originTypeAplly: TypeApply) extends ApplyArgsList {
    def targs: List[TypeTree] = originTypeAplly.args
  }

  sealed trait ApplyArgRecord:
    def term: Term
    def index: Int
    def identArg(existAsync: Boolean): Term

    /** The argument of a call, which is deferred to the compiler plugin (`@makeCPS`): the val of a precomputed argument (it is
      * evaluated before the call), else the original term (the plugin transforms it).
      */
    def deferredArg(existsAsync: Boolean): Term
    def isAsync: Boolean
    def hasShiftedLambda: Boolean

    // means, that the value should be changed during regeneration, event it is sync.
    def shouldBeChangedSync: Boolean

    // means, that the value of argument is independed from the order of evaluation of aguments in a function.
    def noOrderDepended: Boolean

    // means, that this is a CpsDirect context parameter
    def isCpsDirect: Boolean

    // usePrepend: means that args is collected as 'append(...append(...  funcall(..ident...)))`
    //  when some of arguments is async, we should in 'first part'(i.e. in append) - calculate
    //  argument itself, to preserve order of evaluation.  When we have no async arguments, than
    //  we can use unchanged term to be an argument
    def usePrepend(existsAsync: Boolean): Boolean = isAsync || (existsAsync && !noOrderDepended)

    // means, that the value of argument can depend from the order of evaluation of aguments in a function.
    def isOrderDepended = !noOrderDepended

    def shift(): ApplyArgRecord

    def withRuntimeAwait(runtimeAwait: Term): ApplyArgRecord

    def append(tree: CpsTree): CpsTree

  def applyRuntimeAwait(runtimeAwait: Term, arg: Term, resultType: TypeRepr): Term =
    val m = cpsCtx.monad.asTerm
    val mc = cpsCtx.monadContext.asTerm
    // TODO:  think how to setup pos.
    Apply(
      Apply(
        TypeApply(Select.unique(runtimeAwait, "await"), List(Inferred(resultType))),
        List(arg)
      ),
      List(mc)
    )

  case class ApplyArgRepeatRecord(
      term: Term, // Typed(Repeated(...), TypeTree) or Repeated(...)
      repeatedTerm: Repeated,
      index: Int,
      elements: List[ApplyArgRecord],
      seqTypeTree: TypeTree
  ) extends ApplyArgRecord {
    override def usePrepend(existsAsync: Boolean): Boolean = elements.exists(_.usePrepend(existsAsync))

    override def identArg(existsAsync: Boolean): Term = {
      val retval =
        if (usePrepend(existsAsync))
          Typed(Repeated(elements.map(_.identArg(existsAsync)), repeatedTerm.elemtpt), seqTypeTree)
        else if (hasShiftedLambda)
          Typed(Repeated(elements.map(_.identArg(existsAsync)), shiftedElemTpt), shiftSeqTypeTree)
        else
          term
      retval
    }

    override def deferredArg(existsAsync: Boolean): Term =
      if (usePrepend(existsAsync)) Typed(Repeated(elements.map(_.deferredArg(existsAsync)), repeatedTerm.elemtpt), seqTypeTree)
      else term

    override def isAsync = elements.exists(_.isAsync)
    override def hasShiftedLambda = elements.exists(_.hasShiftedLambda)
    override def isCpsDirect: Boolean = false
    override def noOrderDepended = elements.forall(_.noOrderDepended)
    override def shouldBeChangedSync: Boolean = elements.exists(_.shouldBeChangedSync)
    override def shift() = copy(elements = elements.map(_.shift()))

    override def withRuntimeAwait(runtimeAwait: Term): ApplyArgRecord =
      copy(elements = elements.map(_.withRuntimeAwait(runtimeAwait)))

    override def append(tree: CpsTree): CpsTree =
      if (elements.isEmpty)
        tree
      else
        elements.foldRight(tree) { (e, s) =>
          e match
            case e1: ApplyArgNoPrecalcTermRecord =>
              e1.append(s)
            case e1: ApplyArgPrecalcTermRecord =>
              e.append(s)
            case e1: ApplyArgInlinedRecord =>
              // append is called only when an argument is async (see `ApplyArgInlinedRecord.append`)
              if (e1.usePrepend(true)) then e1.append(s) else s
            case _: ApplyArgLambdaRecord => s
            case _ => // incorrect warning
              throw MacroError("Impossible: repeated inside repeated", term.asExpr)
        }

    private def shiftedElemTpt: TypeTree =
      if (repeatedTerm.elemtpt.tpe =:= TypeRepr.of[Any]) then
        // this can be dynamic, leave as is
        repeatedTerm.elemtpt
      else shiftedLambdaTypeTree(repeatedTerm.elemtpt)

    private def shiftSeqTypeTree: TypeTree =

      def notFoundBackup: TypeTree =
        report.warning(s"strange type repeated: $seqTypeTree", term.asExpr)
        seqTypeTree

      seqTypeTree match
        case Applied(rep, args) =>
          if (rep.tpe.typeSymbol == defn.RepeatedParamClass) then Inferred(rep.tpe.appliedTo(shiftedElemTpt.tpe))
          else notFoundBackup
        case Inferred() =>
          seqTypeTree.tpe match
            case AppliedType(rep, List(v)) =>
              if (rep.typeSymbol == defn.RepeatedParamClass) then Inferred(rep.appliedTo(shiftedElemTpt.tpe))
              else notFoundBackup
        case _ =>
          notFoundBackup

  }

  /** @param noOrderDepended the classification of `term` (computed by the builder)
    * @param nullChecks
    *   the checks of the references, from which `term` selects and which can be null (see `QualifierPurity.nullChecks`): when an
    *   argument is async, they are evaluated in the place of `term`, which stays in the call
    */
  case class ApplyArgNoPrecalcTermRecord(
      term: Term,
      index: Int,
      isChanged: Boolean,
      override val isCpsDirect: Boolean,
      noOrderDepended: Boolean,
      nullChecks: List[Term] = Nil
  ) extends ApplyArgRecord {
    override def usePrepend(existsAsync: Boolean): Boolean =
      super.usePrepend(existsAsync) || (existsAsync && nullChecks.nonEmpty)
    def isAsync = false
    def hasShiftedLambda: Boolean = false
    override def shouldBeChangedSync: Boolean = isChanged
    override def identArg(existsAsync: Boolean): Term = term
    override def deferredArg(existsAsync: Boolean): Term = term
    override def shift(): ApplyArgRecord = this
    override def withRuntimeAwait(runtimeAwait: qctx.reflect.Term): ApplyArgRecord = this
    override def append(tree: CpsTree): CpsTree =
      if (nullChecks.isEmpty) then tree else BlockCpsTree(tree.owner, Queue.from(nullChecks), tree)
  }

  case class ApplyArgPrecalcTermRecord(
      term: Term,
      index: Int,
      termCpsTree: CpsTree,
      valDef: ValDef,
      ident: Term,
      override val isCpsDirect: Boolean
  ) extends ApplyArgRecord {
    def isAsync = termCpsTree.isAsync
    def hasShiftedLambda: Boolean = false
    // an argument is precalculated when it is async or not a pure path (see `buildCpsTreeApplyArgRecord`)
    def noOrderDepended = false
    def shouldBeChangedSync: Boolean = termCpsTree.isChanged

    def identArg(existsAsync: Boolean): Term =
      if (existsAsync) then ident
      else if termCpsTree.isChanged then termCpsTree.syncOrigin.get
      else term

    def deferredArg(existsAsync: Boolean): Term =
      if (existsAsync) then ident else term

    override def shift(): ApplyArgRecord = this
    override def withRuntimeAwait(runtimeAwait: qctx.reflect.Term): ApplyArgRecord = this
    override def append(tree: CpsTree): CpsTree =
      ValCpsTree(termCpsTree.owner, valDef, termCpsTree, tree)
  }

  case class ApplyArgLambdaRecord(
      term: Term, // Lambda,  see coding of Lambda in Tasty Reflect.
      index: Int,
      cpsBody: CpsTree,
      optShiftType: Option[ApplicationShiftType],
      optRuntimeAwait: Option[Term],
      existsLambdaUnshift: Boolean,
      owner: Symbol,
      // the result type of the parameter, when the shifted lambda is built with it: the type of the body can be narrower (#187)
      resultType: Option[TypeRepr] = None
  ) extends ApplyArgRecord {

    def hasShiftedLambda: Boolean = cpsBody.isAsync && !existsLambdaUnshift

    def isAsync: Boolean = false

    def isCpsDirect: Boolean = false

    def noOrderDepended: Boolean = true

    def shouldBeChangedSync: Boolean = cpsBody.isChanged || (cpsBody.isAsync && existsLambdaUnshift)

    def identArg(existsAsync: Boolean): Term =
      generateLambda(existsAsync, false)

    def deferredArg(existsAsync: Boolean): Term = term

    def getCaseObjectInstance(childSym: Symbol): Option[Term] =
      if childSym.flags.is(Flags.Module) then Some(Ref(childSym))
      else None

    def generateLambda(existsAsync: Boolean, allowUncontext: Boolean): Term =
      if (cpsCtx.flags.debugLevel >= 15) then
        cpsCtx.log(s"ApplyArgLambdaRecord::identArg, cpsBody=${cpsBody}")
        cpsCtx.log(s"ApplyArgLambdaRecord::identArg, hasShiftedLambda=${hasShiftedLambda}")
      if (hasShiftedLambda || optShiftType.isDefined) then
        val shiftType = optShiftType.getOrElse(ApplicationShiftType.CPS_ONLY)
        val (params, body) = extractParamsAndBody()
        shiftedArgExpr(existsAsync, shiftType, term.tpe, params, body)
      else if (shouldBeChangedSync) then
        val (params, body) = extractParamsAndBody()
        val methodKind =
          if (term.tpe.isContextFunctionType && !allowUncontext) MethodTypeKind.Contextual else MethodTypeKind.Plain
        cpsBody.syncOrigin match
          case Some(syncBody) =>
            if (cpsBody.isChanged) then
              val mt = TransformUtil.lambdaMethodType(methodKind, params, rebuiltResultType(syncBody.tpe.widen))
              rebuildLambda(mt, params, syncBody)
            else term
          case None =>
            if (existsLambdaUnshift) then
              val bodyType = body.tpe.widen
              bodyType.asType match
                case '[Nothing] =>
                  throw MacroError(s"Can't unshift lambda with Nothing type: ${bodyType.show}", posExpr(term))
                case '[F[r]] if bodyType <:< TypeRepr.of[F[r]] =>
                  def flatten(t: Term): Term =
                    '{ ${ cpsCtx.monad }.flatten(${ t.asExprOf[F[F[r]]] }) }.asTerm
                  // for a partial function with a match body each case is flattened, so the match stays on top
                  // (https://github.com/dotty-cps-async/dotty-cps-async/issues/157)
                  val nBody = topMatch(cpsBody.transformed) match
                    case Some(m) if isPartialFunction => mapCases(m, flatten)
                    case _                            => flatten(cpsBody.transformed)
                  val mt = TransformUtil.lambdaMethodType(methodKind, params, rebuiltResultType(bodyType))
                  rebuildLambda(mt, params, nBody)
                case _ =>
                  throw MacroError(s"F[?] expected, we have ${bodyType.show}", term.asExpr)
            else throw MacroError(s"Internal error: unshift is called when it not exists", term.asExpr)
      else term

    def extractParamsAndBody(): (List[ValDef], Term) =
      term match
        case Lambda(params, body) => (params, body)
        case _ =>
          throw MacroError(s"Lambda expexted, we have ${term.asExpr.show}", term.asExpr)

    /** A partial function literal is a closure with the partial function type: ExpandSAMs builds `isDefinedAt` and `applyOrElse`
      * from the cases of the match in the closure body (a body which is not a match is wrapped into `case _ =>`). So a rebuilt
      * partial function keeps the match on top of the body and the closure type.
      */
    private lazy val isPartialFunction: Boolean =
      term.tpe.widen.derivesFrom(partialFunctionType.typeSymbol)

    /** The closure type of the original lambda (a SAM type, also a partial function) with the result type of its method. */
    private lazy val originClosureType: Option[(TypeRepr, TypeRepr)] = TransformUtil.lambdaClosureType(term)

    /** Result type of the rebuilt lambda: for a SAM type (also a partial function) the result type of the original method, so
      * that it agrees with the closure type.
      */
    private def rebuiltResultType(bodyType: TypeRepr): TypeRepr =
      originClosureType.map(_._2).getOrElse(bodyType)

    /** Lambda with the parameters of the original one and the new body; a SAM type (also a partial function) keeps the closure
      * type.
      */
    private def rebuildLambda(mt: MethodType, params: List[ValDef], nBody: Term): Term =
      val lambda = Lambda(owner, mt, (owner, args) => changeArgs(params, args, nBody, owner))
      originClosureType match
        case Some((tpe, _)) => TransformUtil.withClosureType(lambda, tpe)
        case None           => lambda

    /** The match on top of the body, also through trivial wrappers. */
    private def topMatch(body: Term): Option[Match] =
      body match
        case m: Match               => Some(m)
        case Inlined(_, Nil, inner) => topMatch(inner)
        case Block(Nil, inner)      => topMatch(inner)
        case _                      => None

    private def asMatch(body: Term): Match =
      topMatch(body).getOrElse(
        throw MacroError(s"assumed that the body of partial function is Match, we have $body", posExprs(term))
      )

    private def mapCases(m: Match, f: Term => Term): Match =
      Match.copy(m)(m.scrutinee, m.cases.map(cd => CaseDef.copy(cd)(cd.pattern, cd.guard, f(cd.rhs))))

    def shiftedArgExpr(
        existsAsync: Boolean,
        shiftType: ApplicationShiftType,
        identType: TypeRepr,
        params: List[ValDef],
        body: Term
    ): Term =
      identType match
        case idmt @ MethodType(paramNames, paramTypes, ownResType) =>
          val resType = resultType.getOrElse(ownResType)
          val mt = shiftType match
            case ApplicationShiftType.CPS_ONLY => cpsShiftedMethodType(paramNames, paramTypes, resType)
            case ApplicationShiftType.CPS_RUNTIME_AWAIT =>
              if (resultType.isEmpty) then idmt else MethodType(paramNames)(_ => paramTypes, _ => resType)
            case ApplicationShiftType.CPS_DEFERR_TO_PLUGIN =>
              throw MacroError("Internal error: with CPS_DEFERR_TO_PLUGIN we should not call shiftedArgExpr ", term.asExpr)
          createAsyncLambda(mt, resType, params, shiftType, Symbol.spliceOwner)
        case ft @ AppliedType(tp, tparams) =>
          if (ft.isFunctionType) {
            // val paramTypes = tparams.dropRight(1).map(typeOrBoundsToType(_,false))
            val paramTypes = tparams.dropRight(1)
            val resType = resultType.getOrElse(tparams.last)
            val paramNames = params.map(_.name)
            val mt = shiftType match
              case ApplicationShiftType.CPS_ONLY => cpsShiftedMethodType(paramNames, paramTypes, resType)
              case ApplicationShiftType.CPS_RUNTIME_AWAIT =>
                MethodType(paramNames)(_ => paramTypes, _ => resType)
              case ApplicationShiftType.CPS_DEFERR_TO_PLUGIN =>
                throw MacroError("Internal error: with CPS_DEFERR_TO_PLUGIN we should not call shiftedArgExpr ", term.asExpr)
            createAsyncLambda(mt, resType, params, shiftType, Symbol.spliceOwner)
          } else if (tp <:< partialFunctionType) {
            val (tIn, tOut) = tparams match
              case tIn :: tOut :: Nil => (tIn, tOut)
              case _ =>
                throw MacroError(s"PartialFunction should have 2 type parameters, we have $tparams", term.asExpr)
            body match
              case Match(_, _) =>
              case _ =>
                throw MacroError(s"PartialFunction should be represented as Match term, we have $body", posExprs(body, term))
            createAsyncPartialFunction(tIn, resultType.getOrElse(tOut), params, shiftType)
          } else {
            throw MacroError(s"FunctionType expected, we have ${tp}", term.asExpr)
          }
        case at @ AnnotatedType(underlying, anon) =>
          shiftedArgExpr(existsAsync, shiftType, underlying, params, body)
        case Refinement(parent, "apply", _: MethodType) if parent.isFunctionType =>
          // a dependent function type `(x: A) => x.R` (of an inline proxy used as a function value, #174):
          // the shifted lambda has the function type, which it refines, as `A => F[A#R]`
          shiftedArgExpr(existsAsync, shiftType, parent, params, body)
        case other =>
          report.error(
            s"""
                      MethodType expected, we have ${term.tpe}
                      term.show = ${term.show}
                      term.body = ${term}
                      mt = ${other}
                    """
          )
          throw MacroError(s"methodType expected for ${term.asExpr.show}, we have $other", term.asExpr)

    override def shift(): ApplyArgRecord = copy(optShiftType = Some(ApplicationShiftType.CPS_ONLY))
    override def withRuntimeAwait(runtimeAwait: Term): ApplyArgRecord =
      copy(optShiftType = Some(ApplicationShiftType.CPS_RUNTIME_AWAIT), optRuntimeAwait = Some(runtimeAwait))

    def append(a: CpsTree): CpsTree =
      report.warning("lambda in statement position", term.pos)
      BlockCpsTree(owner, Queue(term), a.changeOwner(owner))

    /** The async partial function is built as a closure with the partial function type and the transformed match as body, as
      * typer does for a partial function literal: ExpandSAMs then builds `isDefinedAt` and `applyOrElse` from the cases, so the
      * guards and the extractors are evaluated once in `applyOrElse` (used by `lift` and `collect`), and the default case is
      * added (https://github.com/dotty-cps-async/dotty-cps-async/issues/155).
      */
    private def createAsyncPartialFunction(
        from: TypeRepr,
        to: TypeRepr,
        params: List[ValDef],
        shiftType: ApplicationShiftType
    ): Term =
      if (cpsCtx.flags.debugLevel >= 15) then cpsCtx.log(s"createAsyncPartialFunction: from = $from, to=$to")

      def pureCase(rhs: Term): Term =
        Apply(TypeApply(Select.unique(cpsCtx.monad.asTerm, "pure"), List(Inferred(to))), List(rhs))

      // the case is `F[r]`, where `r` is the (widened) type of the match, which conforms to `to`
      def awaitCase(runtimeAwait: Term)(rhs: Term): Term =
        rhs.tpe.widen.asType match
          case '[F[r]] if rhs.tpe.widen <:< TypeRepr.of[F[r]] => applyRuntimeAwait(runtimeAwait, rhs, TypeRepr.of[r])
          case _ => throw MacroError(s"F[?] expected, we have ${rhs.tpe.widen.show}", posExprs(term))

      // The body can be sync, when the partial function is shifted because of other arguments.
      // With CPS_RUNTIME_AWAIT the partial function keeps its type, and the result of each async case is awaited.
      val (resType, nMatch) = shiftType match
        case ApplicationShiftType.CPS_ONLY =>
          val toInF = TypeRepr.of[F].appliedTo(List(to))
          cpsBody.syncOrigin match
            case Some(syncBody) => (toInF, mapCases(asMatch(syncBody), pureCase))
            case None           => (toInF, asMatch(cpsBody.transformed))
        case ApplicationShiftType.CPS_RUNTIME_AWAIT =>
          cpsBody.syncOrigin match
            case Some(syncBody) => (to, asMatch(syncBody))
            case None =>
              optRuntimeAwait match
                case Some(runtimeAwait) => (to, mapCases(asMatch(cpsBody.transformed), awaitCase(runtimeAwait)))
                case None =>
                  throw MacroError("Internal error: optRuntimeAwait should be defined", posExprs(term))
        case ApplicationShiftType.CPS_DEFERR_TO_PLUGIN =>
          throw MacroError("Internal error: with CPS_DEFERR_TO_PLUGIN we should not call createAsyncPartialFunction", posExprs(term))
      val mt = MethodType(params.map(_.name))(_ => List(from), _ => resType)
      val lambda = Lambda(Symbol.spliceOwner, mt, (owner, args) => changeArgs(params, args, nMatch, owner))
      TransformUtil.withClosureType(lambda, partialFunctionType.appliedTo(List(from, resType)))

    /** @param resType
      *   the result type of the shifted lambda: of the parameter (`resultType`, #187) or of the original lambda. A sync body (of a
      *   lambda, which is shifted because of the other arguments) is cast to it before it is put into the monad: its own type can
      *   be narrower (`"a"` for `"a" | "b"`, #177), and `F` can be invariant. So is an async body, which was transformed without
      *   the type of the parameter (a lambda in an inlined argument).
      */
    private def createAsyncLambda(
        mt: MethodType,
        resType: TypeRepr,
        params: List[ValDef],
        shiftType: ApplicationShiftType,
        owner: Symbol
    ): Term =
      val typedBody =
        if (resultType.isDefined) then cpsBody.castOtpeInMonad(resType)
        else if (!cpsBody.isAsync && !TransformUtil.hasFreeParamRefs(resType)) then
          cpsBody.castOtpe(TransformUtil.veryWiden(resType, widenLiterals = false))
        else cpsBody
      val transformedBody = typedBody.transformed
      val nBody = shiftType match
        case ApplicationShiftType.CPS_ONLY => transformedBody
        case ApplicationShiftType.CPS_RUNTIME_AWAIT =>
          optRuntimeAwait match
            case Some(runtimeAwait) =>
              applyRuntimeAwait(runtimeAwait, transformedBody, mt.resType)
            case None =>
              throw MacroError("Internal error: optRuntimeAwait should be defined", posExprs(term))
        case ApplicationShiftType.CPS_DEFERR_TO_PLUGIN =>
          throw MacroError("Internal error: with CPS_DEFERR_TO_PLUGIN we should not call createAsyncLambda ", term.asExpr)
      Lambda(owner, mt, (owner, args) => changeArgs(params, args, nBody, owner))

    private def changeArgs(params: List[ValDef], nParams: List[Tree], body: Term, owner: Symbol): Term =
      TransformUtil.substituteLambdaParams(params, nParams, body, owner)

  }

  case class ApplyArgNamedRecord(term: NamedArg, name: String, nested: ApplyArgRecord) extends ApplyArgRecord {

    def index: Int = nested.index

    def hasShiftedLambda: Boolean = nested.hasShiftedLambda
    def isAsync: Boolean = nested.isAsync
    def noOrderDepended = nested.noOrderDepended
    def shouldBeChangedSync = nested.shouldBeChangedSync
    def isCpsDirect: Boolean = nested.isCpsDirect
    override def usePrepend(existsAsync: Boolean): Boolean = nested.usePrepend(existsAsync)
    def identArg(existsAsync: Boolean): Term = NamedArg(name, nested.identArg(existsAsync))
    def deferredArg(existsAsync: Boolean): Term = NamedArg(name, nested.deferredArg(existsAsync))
    def shift(): ApplyArgRecord = copy(nested = nested.shift())
    def withRuntimeAwait(runtimeAwait: Term): ApplyArgRecord = copy(nested = nested.withRuntimeAwait(runtimeAwait))
    def append(a: CpsTree): CpsTree =
      nested.append(a)

  }

  /** A spliced sequence argument `xs*`: `Typed(xs, tpt)` with the repeated type as `tpt`. The record of the sequence `xs` is
    * nested: when it is bound to a val, the val has the type of the sequence, and the call gets `a0*`
    * (https://github.com/dotty-cps-async/dotty-cps-async/issues/183).
    */
  case class ApplyArgSplicedSeqRecord(term: Typed, nested: ApplyArgRecord) extends ApplyArgRecord {

    private def splice(seq: Term): Term =
      if (seq eq term.expr) then term else Typed.copy(term)(seq, term.tpt)

    def index: Int = nested.index
    def hasShiftedLambda: Boolean = nested.hasShiftedLambda
    def isAsync: Boolean = nested.isAsync
    def noOrderDepended = nested.noOrderDepended
    def shouldBeChangedSync = nested.shouldBeChangedSync
    def isCpsDirect: Boolean = false
    override def usePrepend(existsAsync: Boolean): Boolean = nested.usePrepend(existsAsync)
    def identArg(existsAsync: Boolean): Term = splice(nested.identArg(existsAsync))
    def deferredArg(existsAsync: Boolean): Term = splice(nested.deferredArg(existsAsync))
    def shift(): ApplyArgRecord = copy(nested = nested.shift())
    def withRuntimeAwait(runtimeAwait: Term): ApplyArgRecord = copy(nested = nested.withRuntimeAwait(runtimeAwait))
    def append(a: CpsTree): CpsTree = nested.append(a)

  }

  case class ApplyArgByNameRecord(
      term: Term,
      index: Int,
      cpsTree: CpsTree,
      optShiftType: Option[ApplicationShiftType],
      optRuntimeAwait: Option[Term],
      // the type, with which the argument is transformed (`TransformUtil.veryWiden` with the type of the parameter as expected)
      argType: TypeRepr
  ) extends ApplyArgRecord {

    def deferredArg(existsAsync: Boolean): Term = term

    def identArg(existsAsync: Boolean): Term =
      optShiftType match
        case None =>
          // not shifted: the argument is sync, it can be changed (a lambda with the result in the monad is unshifted, #228)
          if (cpsTree.isChanged) then
            cpsTree.syncOrigin.getOrElse(
              throw MacroError("Internal error: an async by-name argument is not shifted", posExprs(term))
            )
          else term
        case Some(shiftType) =>
          // A sync argument is cast to the type, with which it is transformed, before it is put into the monad: it keeps a
          // literal type, required by the parameter, and does not keep singleton types of terms (#177). So is an async argument,
          // which was transformed without this type (in an inlined argument)
          val typedTree = cpsTree.castOtpeInMonad(argType)
          val shiftedArgType = TransformUtil.veryWiden(typedTree.otpe, widenLiterals = false)
          val rType = shiftType match
            case ApplicationShiftType.CPS_ONLY             => TypeRepr.of[F].appliedTo(List(shiftedArgType))
            case ApplicationShiftType.CPS_RUNTIME_AWAIT    => shiftedArgType
            case ApplicationShiftType.CPS_DEFERR_TO_PLUGIN => shiftedArgType
          val mt = MethodType(List())(_ => List(), _ => rType)
          Lambda(
            Symbol.spliceOwner,
            mt,
            (owner, args) =>
              val transformedBody = typedTree.transformed
              val nBody = shiftType match
                case ApplicationShiftType.CPS_ONLY => transformedBody
                case ApplicationShiftType.CPS_RUNTIME_AWAIT =>
                  optRuntimeAwait match
                    case Some(runtimeAwait) =>
                      applyRuntimeAwait(runtimeAwait, transformedBody, rType)
                    case None =>
                      throw MacroError("Internal error: optRuntimeAwait should be defined", posExprs(term))
                case ApplicationShiftType.CPS_DEFERR_TO_PLUGIN => term
              nBody.changeOwner(owner)
          )

    def isAsync: Boolean = false // have shifted-lambda but not async themself cpsTree.isAsync
    def hasShiftedLambda: Boolean = cpsTree.isAsync || optShiftType.isDefined
    def noOrderDepended: Boolean = true
    def isCpsDirect: Boolean = false
    def shouldBeChangedSync: Boolean = cpsTree.isChanged
    override def shift() = copy(optShiftType = Some(ApplicationShiftType.CPS_ONLY))

    override def withRuntimeAwait(runtimeAwait: qctx.reflect.Term): ApplyArgRecord =
      copy(optShiftType = Some(ApplicationShiftType.CPS_RUNTIME_AWAIT), optRuntimeAwait = Some(runtimeAwait))

    override def append(tree: CpsTree): CpsTree =
      throw MacroError("Impossible: preprend in by-name", term.asExpr)
      // tree

  }

  /** An argument of a value parameter, which is the call of an inline method with bindings (`Inlined(call, bindings, body)`):
    * `nested` is the record of the body, which can refer to the bindings. When the argument is evaluated before the call
    * (`usePrepend`), the rest of the computation is in the scope of the bindings (`append`). Otherwise the bindings stay in the
    * call with the argument: `Inlined(call, bindings, <argument of nested>)`, e.g. for a shifted async lambda, which refers to the
    * proxy of an async lambda (https://github.com/dotty-cps-async/dotty-cps-async/issues/216). The bindings of `tree` are the ones
    * before the first async binding of the call: the others are awaited in `nested`, which is then async, so the argument is
    * evaluated before the call (#229).
    */
  case class ApplyArgInlinedRecord(tree: InlinedCpsTree, nested: ApplyArgRecord) extends ApplyArgRecord {
    def index: Int = nested.index
    def term: Term =
      Inlined(tree.origin.call, tree.bindings, nested.term)
    def hasShiftedLambda: Boolean = nested.hasShiftedLambda
    def isAsync: Boolean = nested.isAsync
    def noOrderDepended = nested.noOrderDepended && bindingsNoOrderDepended
    def isCpsDirect: Boolean = nested.isCpsDirect
    def shouldBeChangedSync: Boolean = nested.shouldBeChangedSync

    // the bindings with effects are evaluated before a later async argument, also when the body is not (a lambda)
    override def usePrepend(existsAsync: Boolean): Boolean =
      nested.usePrepend(existsAsync) || (existsAsync && !bindingsNoOrderDepended)

    /** The bindings have no effects (the proxy of a lambda, the def proxy of a by-name parameter, a pure path): they can be
      * evaluated after a later async argument.
      */
    private lazy val bindingsNoOrderDepended: Boolean =
      tree.bindings.forall {
        case ValDef(_, _, Some(rhs)) => bareLambda(rhs).isDefined || termIsNoOrderDepended(rhs)
        case _                       => true
      }

    private def withBindings(arg: Term): Term =
      Inlined(tree.origin.call, tree.bindings, arg)

    def identArg(existsAsync: Boolean): Term =
      if (usePrepend(existsAsync)) then nested.identArg(existsAsync)
      else withBindings(nested.identArg(existsAsync))

    // not prepended: the original argument, which the plugin transforms
    def deferredArg(existsAsync: Boolean): Term =
      if (usePrepend(existsAsync)) then nested.deferredArg(existsAsync)
      else tree.origin

    def shift(): ApplyArgRecord = copy(nested = nested.shift())
    def withRuntimeAwait(runtimeAwait: Term): ApplyArgRecord = copy(nested = nested.withRuntimeAwait(runtimeAwait))

    // is called only when an argument is async: `usePrepend(false)` holds only for an async record
    def append(a: CpsTree): CpsTree =
      val na = if (nested.usePrepend(true)) then nested.append(a) else a
      InlinedCpsTree(tree.owner, tree.origin, tree.bindings, na)
  }

  /** A sync argument, which gives the same value without other effects when it is evaluated after a later async argument (also
    * more than once): a pure path (a val, `this`, a literal, a spliced val `xs*`), as a qualifier (see [[QualifierPurity]]). Other
    * sync arguments (a var, a def, a lazy val, an object with initialization code, a by-name parameter, a method call, a new
    * instance, ...) are evaluated into a val before the async argument, to keep the Scala evaluation order
    * (https://github.com/dotty-cps-async/dotty-cps-async/issues/170).
    */
  def termIsNoOrderDepended(x: Term): Boolean =
    QualifierPurity.of(using qctx)(x) == QualifierPurity.PurePath
