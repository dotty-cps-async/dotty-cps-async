package cps.macros.forest.application

import cps._
import cps.macros._
import cps.macros.common._
import cps.macros.forest._
import cps.macros.misc._

trait ApplyArgBuilderScope[F[_], CT, CC <: CpsMonadContext[F]] {

  thisTreeTransform: TreeTransformScope[F, CT, CC] =>

  import qctx.reflect._

  case class BuildApplyArgsAcc(
      posIndex: Int = 0,
      paramIndex: Int = 0,
      wasNamed: Boolean = false,
      repeatedElemType: Option[TypeRepr] = None,
      inNamed: Boolean = false,
      records: Seq[ApplyArgRecord] = IndexedSeq.empty,
      filledNamed: Set[Int] = Set.empty
  ) {

    /** the elements of varargs are built (of type `repeatedElemType`) */
    def inRepeat: Boolean = repeatedElemType.isDefined

    def advance(record: ApplyArgRecord): BuildApplyArgsAcc =
      if (inRepeat)
        copy(posIndex = posIndex + 1, records = records.appended(record))
      else if (inNamed)
        copy(posIndex = posIndex + 1, wasNamed = true, records = records.appended(record))
      else
        copy(posIndex = posIndex + 1, paramIndex = paramIndex + 1, records = records.appended(record))

    def advanceNamed(record: ApplyArgRecord, index: Int): BuildApplyArgsAcc =
      if (wasNamed || paramIndex == 0)
        copy(records = records.appended(record), filledNamed = filledNamed + index)
      else
        copy(wasNamed = true, records = records.appended(record), filledNamed = (0 until paramIndex).toSet + index)

  }

  object O { // fix arround https://github.com/lampepfl/dotty/issues/9074

    def buildApplyArgsRecords(paramsDescriptor: MethodParamsDescriptor, args: List[qctx.reflect.Term])(
        owner: Symbol
    ): List[ApplyArgRecord] = {
      buildApplyArgsRecordsAcc(paramsDescriptor, args, owner, BuildApplyArgsAcc()).records.toList
    }

    def buildApplyArgsRecordsAcc(
        paramsDescriptor: MethodParamsDescriptor,
        args: List[Term],
        owner: Symbol,
        acc: BuildApplyArgsAcc
    ): BuildApplyArgsAcc = {
      args.foldLeft(acc) { (s, e) =>
        buildApplyArgRecord(paramsDescriptor, e, s)(owner)
      }

    }

    def buildApplyArgRecord(paramsDescriptor: MethodParamsDescriptor, t: Term, acc: BuildApplyArgsAcc)(
        owner: Symbol
    ): BuildApplyArgsAcc = {
      import scala.quoted.Quotes
      import scala.quoted.Expr

      if cpsCtx.flags.debugLevel >= 15 then cpsCtx.log(s"buildApplyArgRecord: pos=${acc.posIndex}, t=${safeShow(t)} ")
      // the type of the parameter is expected (its underlying type for a by-name parameter, the element type for varargs): the
      // widened type of the argument can not conform to it (#166, #177)
      val expectedType =
        acc.repeatedElemType.orElse(
          paramsDescriptor.paramType(acc.paramIndex).map {
            case ByNameType(underlying) => underlying
            case other                  => other
          }
        )
      // a by-name argument is put into the monad with the expected type, when the call is shifted (#187)
      val isByName = !acc.inRepeat && paramsDescriptor.isByName(acc.paramIndex)
      t match {
        case tr @ Typed(r @ Repeated(rargs, tpt), tpt1) =>
          // TODO: in nested context
          val accRepeated = O.buildApplyArgsRecordsAcc(
            paramsDescriptor,
            rargs,
            owner,
            acc.copy(repeatedElemType = Some(tpt.tpe), records = IndexedSeq.empty)
          )
          val nextRecord = ApplyArgRepeatRecord(tr, r, acc.posIndex, accRepeated.records.toList, tpt1)
          acc.advance(nextRecord).copy(posIndex = accRepeated.posIndex)
        case r @ Repeated(rargs, tpt) =>
          // TODO: in nested context
          // repeated without typed. Impossible?..  let's put warning and process.
          // val tr = Typed.copy(r)(r,Inferred(r.tpe.widen))
          // report.warning(s"repeated without type, t=${t.show}", posExpr(t))
          val accRepeated = O.buildApplyArgsRecordsAcc(
            paramsDescriptor,
            rargs,
            owner,
            acc.copy(repeatedElemType = Some(tpt.tpe), records = IndexedSeq.empty)
          )
          val nextRecord = ApplyArgRepeatRecord(r, r, acc.posIndex, accRepeated.records.toList, tpt)
          acc.advance(nextRecord).copy(posIndex = accRepeated.posIndex)
        case spliced @ Typed(seq, tpt) if tpt.tpe.typeSymbol == defn.RepeatedParamClass =>
          // a spliced sequence `xs*`: the sequence is the argument, the call gets it with `*`
          // (https://github.com/dotty-cps-async/dotty-cps-async/issues/183)
          val nested = buildApplyArgRecord(paramsDescriptor, seq, acc.copy(records = IndexedSeq.empty))(owner).records.head
          acc.advance(ApplyArgSplicedSeqRecord(spliced, nested))
        case lambda @ Lambda(params, body) =>
          // mb, this will not work, for expressions, which return block.
          //  look's like somewhere in future, better add 'shifted' case to CpsExpr
          // the result type of the parameter is expected, and the body is transformed with it (#187); otherwise the declared
          // result type of the lambda is expected (#177)
          val expectedResultType = parameterResultType(expectedType, body.tpe)
          val cpsBody = expectedResultType match
            case Some(_) => runRoot(body, expectedType = expectedResultType, asExpected = true)(owner)
            case None    => runRoot(body, expectedType = TransformUtil.lambdaResultType(lambda))(owner)
          // a body which is a lambda (a curried function) is not transformed with the expected type
          val resultType = expectedResultType.filter(_ => !cpsBody.isLambda)
          val nextRecord = if (paramsDescriptor.isByName(acc.paramIndex)) {
            throw MacroError("passing lamda as byName params is not supported yet", posExpr(t))
          } else {
            ApplyArgLambdaRecord(lambda, acc.posIndex, cpsBody, None, None, isInMonad(body.tpe), owner, resultType)
          }
          acc.advance(nextRecord)
        case namedArg @ NamedArg(name, arg) =>
          paramsDescriptor.paramIndex(name) match
            case Some(realIndex) =>
              val namedAcc = acc.copy(inNamed = true, paramIndex = realIndex, records = IndexedSeq.empty)
              val nested = buildApplyArgRecord(paramsDescriptor, arg, namedAcc)(owner).records.head
              if (realIndex == acc.paramIndex && !acc.wasNamed)
                acc.advance(nested)
              else
                acc.advanceNamed(nested, realIndex)
            case None =>
              throw MacroError(s"Can't find parameter with name $name", posExpr(t))
        case Block(Nil, last) =>
          buildApplyArgRecord(paramsDescriptor, last, acc)(owner)
        case inlined @ Inlined(call, bindings, body) =>
          if (bindings.isEmpty)
            val nested = buildApplyArgRecord(paramsDescriptor, body, acc.copy(records = IndexedSeq.empty))(owner).records.head
            acc.advance(nested)
          else if (paramsDescriptor.isByName(acc.paramIndex)) then
            // the bindings are a part of the by-name argument: they are evaluated at each evaluation of the argument (#216)
            val cpsInlined = runInlined(inlined, expectedType, asExpected = isByName)(owner)
            buildCpsTreeApplyArgRecord(paramsDescriptor, inlined, cpsInlined, acc, expectedType)(owner)
          else
            runInlined(inlined, expectedType, asExpected = isByName)(owner) match
              case inlined @ InlinedCpsTree(inlineOwner, origin, binding, cpsNested) =>
                // the body of `origin`: the term can be moved to `owner`, with new symbols of the bindings (see `runInlined`)
                val nested = buildCpsTreeApplyArgRecord(
                  paramsDescriptor,
                  origin.body,
                  cpsNested,
                  acc.copy(records = IndexedSeq.empty),
                  expectedType
                )(owner).records.head
                acc.advance(ApplyArgInlinedRecord(inlined, nested))
              case nonInlined =>
                buildCpsTreeApplyArgRecord(paramsDescriptor, body, nonInlined, acc, expectedType)(owner)
        case _ =>
          if cpsCtx.flags.debugLevel >= 15 then
            cpsCtx.log(s"paramType=${paramsDescriptor.paramType(acc.paramIndex)}")
            cpsCtx.log(s"byName=${paramsDescriptor.isByName(acc.paramIndex)}")
          val termCpsTree = runRoot(t, expectedType = expectedType, asExpected = isByName)(owner)
          buildCpsTreeApplyArgRecord(paramsDescriptor, t, termCpsTree, acc, expectedType)(owner)

      }
    }

    /** The result type of the function (or partial function) type `expectedType` of a parameter, when the body of a lambda
      * argument (of type `bodyType`) can be transformed with it: the shifted lambda is `A => F[B]` for the parameter `f: A => B`,
      * and the type of the body can be narrower than `B` (#187). Not for a body in the monad (`x => { await(a); Future(x) }`):
      * such a lambda can be unshifted, with the type of its body.
      */
    def parameterResultType(expectedType: Option[TypeRepr], bodyType: TypeRepr): Option[TypeRepr] =
      expectedType
        .filter(_ => !isInMonad(bodyType))
        .map(_.dealias)
        .collect {
          case ft @ AppliedType(_, targs) if ft.isFunctionType                        => targs.last
          case AppliedType(tycon, List(_, out)) if tycon <:< partialFunctionType => out
        }
        .filter(e => TransformUtil.veryWiden(bodyType, Some(e), asExpected = true) =:= e)

    /** @param expectedType the expected type, with which `termCpsTree` was built */
    def buildCpsTreeApplyArgRecord(
        paramsDescriptor: MethodParamsDescriptor,
        t: Term,
        termCpsTree: CpsTree,
        acc: BuildApplyArgsAcc,
        expectedType: Option[TypeRepr]
    )(
        owner: Symbol
    ): BuildApplyArgsAcc = {
      if cpsCtx.flags.debugLevel >= 15 then
        cpsCtx.log(s"buildCpsTreeApplyArgRecord: termCpsTree = ${termCpsTree}")
        cpsCtx.log(s"buildCpsTreeApplyArgRecord: t = ${t.show}")
        cpsCtx.log(s"acc = ${acc}")

      // the classification of a sync argument (see `termIsNoOrderDepended`), computed once
      lazy val syncPurity: Option[QualifierPurity] =
        if (termCpsTree.isAsync) then None else Some(QualifierPurity.of(using qctx)(t))
      if (paramsDescriptor.isByName(acc.paramIndex)) acc.advance(ApplyArgByNameRecord(t, acc.posIndex, termCpsTree, None, None, TransformUtil.veryWiden(t.tpe, expectedType, asExpected = true)))
      else if (syncPurity.contains(QualifierPurity.PurePath)) then
        if (!termCpsTree.isChanged) then
          val nullChecks = QualifierPurity.nullChecks(using qctx)(t)
          acc.advance(
            ApplyArgNoPrecalcTermRecord(t, acc.posIndex, false, paramsDescriptor.isCpsDirect(acc.paramIndex), true, nullChecks)
          )
        else
          val changed = termCpsTree.syncOrigin.get
          acc.advance(
            ApplyArgNoPrecalcTermRecord(
              changed,
              acc.posIndex,
              true,
              paramsDescriptor.isCpsDirect(acc.paramIndex),
              termIsNoOrderDepended(changed)
            )
          )
      else if (termCpsTree.isLambda)
        termCpsTree match
          case AsyncLambdaCpsTree(owner, originLambda, params, cpsBody, otpe) =>
            // the body was transformed without the type of the parameter
            val resultType = parameterResultType(expectedType, cpsBody.otpe).filter(_ => !cpsBody.isLambda)
            val nextRecord =
              ApplyArgLambdaRecord(originLambda, acc.posIndex, cpsBody, None, None, isInMonad(otpe), owner, resultType)
            acc.advance(nextRecord)
          case inlinedLambda @ InlinedCpsTree(_, origin, _, nested) =>
            // the call of an inline method, which returns a lambda, in the body of an inlined argument: the lambda refers to the
            // bindings (#216)
            val nestedRecord =
              buildCpsTreeApplyArgRecord(paramsDescriptor, origin.body, nested, acc.copy(records = IndexedSeq.empty), expectedType)(
                owner
              ).records.head
            acc.advance(ApplyArgInlinedRecord(inlinedLambda, nestedRecord))
          case BlockCpsTree(blockOowner, prevs, last) =>
            // TODO: create instance of ApplyArgLambdaBlockRecord
            throw MacroError(s"Lambda inside blocks is not supported in arguments yet", posExpr(t))
          case _ =>
            throw MacroError(s"Lambda expected", posExpr(t))
      else
        val argName: String = "a" + acc.posIndex // TODO: get name from params
        val widened = TransformUtil.veryWiden(t.tpe, expectedType)
        // a sync reference or call whose value is a stable path (a lazy val, an object, `get` where `def get: b.type`) keeps its
        // singleton type: the types of the next parameters can depend on it (`def g(x: A)(y: x.T)`), as for a bound qualifier.
        // (Not an async or a changed argument, or other trees with a singleton type, e.g. a block `{ ...; x }`: the transformed
        // tree can have the widened type.)
        val isRefOrCall = t match
          case Ident(_) | Select(_, _) | Apply(_, _) | TypeApply(_, _) => true
          case _                                                         => false
        val widenType =
          if (syncPurity.isDefined && !termCpsTree.isChanged && isRefOrCall) then
            QualifierPurity.bindingType(using qctx)(t, widened)
          else widened
        val symbol = Symbol.newVal(Symbol.spliceOwner, argName, widenType, Flags.EmptyFlags, Symbol.noSymbol)
        val valDef = symbol.tree match
          case v @ ValDef(_, _, _) => v
          case _ =>
            throw MacroError("Impossible internal error, create ValDef but have ${symbol.tree}", posExpr(t))
        val ident = Ref(symbol)
        if (cpsCtx.flags.debugLevel > 15)
          cpsCtx.log(s"buildApplyArg: Precacl, t=$t\n, termCpsTree=${termCpsTree}\n, i=${acc.posIndex}")
        // an unchanged sync argument already has a subtype of `widenType` (its singleton type, `veryWiden` of its type): it is not
        // cast, a cast would mark the call as changed. An inline call with such a call in a binding (`new InferAsyncArg(m)` of an
        // inner `async`, with `m` a lazy val) would get a new binding, while the types in its body refer to the old one (#244).
        val argCpsTree =
          if (!termCpsTree.isAsync && !termCpsTree.isChanged) then termCpsTree else termCpsTree.castOtpe(widenType)
        acc.advance(
          ApplyArgPrecalcTermRecord(
            t,
            acc.posIndex,
            argCpsTree,
            valDef,
            ident,
            paramsDescriptor.isCpsDirect(acc.paramIndex)
          )
        )

    }

  }

}
