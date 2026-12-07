package cps.plugin.forest

import dotty.tools.dotc.*
import core.*
import core.Contexts.*
import core.Types.*
import core.Symbols.*
import core.Decorators.*
import core.Definitions.*
import core.StdNames
import ast.tpd.*
import cps.plugin.*
import cps.plugin.AsyncKind.AsyncLambda

object InlinedTransform {

  sealed trait BindingRecord {

    def origin: MemberDef

    def newBinding: Option[MemberDef]

    def generateFlatMap(tail: CpsTree, owner: Symbol)(using Context, CpsTopLevelContext): Option[CpsTree]

    /** The replacement of `proxy.apply[targs](args)`, where `proxy` is a reference to the origin of this record;
      * `args` are already substituted.
      */
    def substituteApply(tree: Tree, targs: List[Tree], args: => List[Tree])(using Context, CpsTopLevelContext): Option[Tree] =
      None

    /** The replacement of a reference to the origin of this record, which is not the function of an application. */
    def substituteRef(tree: Ident)(using Context, CpsTopLevelContext): Option[Tree] = None

  }

  case class UnchangedBindingRecord(origin: MemberDef) extends BindingRecord {
    def newBinding: Option[MemberDef] = {
      Some(origin)
    }
    def generateFlatMap(tail: CpsTree, owner: Symbol)(using Context, CpsTopLevelContext): Option[CpsTree] = None
  }

  case class SyncChangedBindingRecord(origin: ValOrDefDef, newValDef: ValOrDefDef) extends BindingRecord {
    def newBinding: Option[MemberDef] = {
      Some(newValDef)
    }
    def generateFlatMap(tail: CpsTree, owner: Symbol)(using Context, CpsTopLevelContext): Option[CpsTree] = None
    override def substituteRef(tree: Ident)(using Context, CpsTopLevelContext): Option[Tree] =
      if (origin.symbol == newValDef.symbol) None
      else Some(ref(newValDef.symbol))
  }

  case class AdoptedValDefChange(asyncLambdaValDef: Option[ValDef], adoptedRhs: CpsTree)

  def adoptTailToInternalKind(origin: ValDef, owner: Symbol, tail: CpsTree, internalKind: AsyncKind)(using
      Context,
      CpsTopLevelContext
  ): AdoptedValDefChange = {
    internalKind match
      case AsyncKind.Sync =>
        AdoptedValDefChange(None, tail)
      case AsyncKind.Async(v) =>
        val idSym = Symbols.newSymbol(owner, "xId".toTermName, Flags.EmptyFlags, tail.valueType, Symbols.NoSymbol)
        val idVal = ValDef(idSym)
        val idRef = ref(idSym)
        val nextCpsTree = FlatMapCpsTree(
          origin.rhs,
          tail.owner,
          tail,
          FlatMapCpsTreeArgument(Some(idVal), CpsTree.unchangedPure(idRef, tail.owner))
        )
        adoptTailToInternalKind(origin, owner, nextCpsTree, v)
      case AsyncKind.AsyncLambda(bodyKind) =>
        val lambdaName = (origin.name.toString + "$async").toTermName
        val lambdaValSym = Symbols.newSymbol(owner, lambdaName, Flags.Synthetic, tail.transformedType)
        val lambdaVal = ValDef(lambdaValSym, tail.transformed.changeOwner(tail.owner, lambdaValSym))
        AdoptedValDefChange(Some(lambdaVal), tail)
  }

  case class AsyncChangedBindingRecord(origin: ValDef, cpsedRhs: CpsTree, adoptedValDefChange: AdoptedValDefChange)
      extends BindingRecord {

    lazy val asyncLambdaValDef: Option[ValDef] = adoptedValDefChange.asyncLambdaValDef
    lazy val adoptedRhs = adoptedValDefChange.adoptedRhs

    override def newBinding: Option[MemberDef] = {
      asyncLambdaValDef
    }

    override def generateFlatMap(tail: CpsTree, owner: Symbol)(using Context, CpsTopLevelContext): Option[CpsTree] = {
      val tailAsyncKind =
        try {
          tail.asyncKind
        } catch {
          case ex: Throwable =>
            report.error(s"Error in tail.asyncKind: ${ex.getMessage}", tail.origin.srcPos)
            if (summon[CpsTopLevelContext].debugSettings.debugLevel > 0) then
              println(s"tail = ${tail.show}")
            throw CpsTransformException(s"Error in tail.asyncKind", tail.origin.srcPos)
        }
      adoptedRhs.asyncKind match
        case AsyncLambda(bodyKind) =>
          if (asyncLambdaValDef.isEmpty) then
            throw CpsTransformException(s"Internal error: no lambdaValDef in AsyncChangedBindingRecord", origin.srcPos)
          // the async lambda is defined in the bindings of the new inlined term (`newBinding`): a second definition
          // of the same symbol before the inlined term breaks the owners, when the trees are moved to a new owner (#174)
          None
        case _ =>
          val retval = tail.asyncKind match
            case AsyncKind.Sync =>
              MapCpsTree(origin.rhs, owner, adoptedRhs, MapCpsTreeArgument(Some(origin), tail))
            case AsyncKind.Async(v) =>
              FlatMapCpsTree(origin.rhs, owner, adoptedRhs, FlatMapCpsTreeArgument(Some(origin), tail))
            case AsyncKind.AsyncLambda(bodyKind) =>
              // the tail is the inlined term, which is an async lambda only with an async body (a lambda with a sync body
              // is a sync value): the result would be a shifted lambda in the monad
              throw CpsTransformException(
                "async lambda as the result of an inline call with an async argument is not supported",
                tail.origin.srcPos
              )
          Some(retval)
    }

    override def substituteApply(tree: Tree, targs: List[Tree], args: => List[Tree])(using
        Context,
        CpsTopLevelContext
    ): Option[Tree] =
      asyncLambdaValDef.map(nValDef => asyncLambdaApply(nValDef.symbol, tree, targs, args))

    override def substituteRef(tree: Ident)(using Context, CpsTopLevelContext): Option[Tree] =
      asyncLambdaValDef.map(nValDef => asyncLambdaValue(origin, nValDef.symbol, tree))

  }

  /** The proxy of a by-name parameter (`def x$proxy1: T = <arg>`) with an async right part: the argument is evaluated at
    * each reference, so the new proxy is a `def` with the transformed right part, and each reference is awaited (#188).
    * `rhsType` is the type of the argument, which can be narrower than the type of the parameter: the new def is in the
    * monad of it.
    */
  case class AsyncDefBindingRecord(origin: DefDef, newDef: DefDef, kind: AsyncKind, rhsType: Type) extends BindingRecord {

    override def newBinding: Option[MemberDef] = Some(newDef)

    override def generateFlatMap(tail: CpsTree, owner: Symbol)(using Context, CpsTopLevelContext): Option[CpsTree] = None

    override def substituteApply(tree: Tree, targs: List[Tree], args: => List[Tree])(using
        Context,
        CpsTopLevelContext
    ): Option[Tree] =
      kind match
        case AsyncKind.AsyncLambda(_) => Some(asyncLambdaApply(newDef.symbol, tree, targs, args))
        case _                        => None

    override def substituteRef(tree: Ident)(using Context, CpsTopLevelContext): Option[Tree] =
      kind match
        case AsyncKind.AsyncLambda(_) => Some(asyncLambdaValue(origin, newDef.symbol, tree))
        case _ => Some(insertAwait(ref(newDef.symbol).withSpan(tree.span), rhsType))

  }

  /** `proxy.apply[targs](args)` for the proxy of an async lambda: `await(newSym.apply[targs](args))`. */
  def asyncLambdaApply(newSym: Symbol, tree: Tree, targs: List[Tree], args: List[Tree])(using
      Context,
      CpsTopLevelContext
  ): Tree = {
    val nSelect = Select(ref(newSym), StdNames.nme.apply)
    val nFun = if (targs.isEmpty) nSelect else TypeApply(nSelect, targs)
    insertAwait(Apply(nFun, args), tree.tpe.widen)
  }

  /** The proxy `origin` of an async lambda as a function value: `(x1, ... xN) => await(newSym.apply(x1, ... xN))`. */
  def asyncLambdaValue(origin: ValOrDefDef, newSym: Symbol, tree: Ident)(using ctx: Context, tctx: CpsTopLevelContext): Tree =
    origin.tpt.tpe.widen.member(StdNames.nme.apply).info match
      case mt: MethodType =>
        val meth = Symbols.newAnonFun(ctx.owner, mt)
        val closure = Closure(
          meth,
          tss => {
            val args = tss.head
            val nTree = Apply(Select(ref(newSym), StdNames.nme.apply), args)
            insertAwait(nTree, mt.instantiate(args.map(_.tpe)).widen)
          }
        )
        closure.withSpan(tree.span)
      case other =>
        throw CpsTransformException(
          s"function type expected for ${origin.symbol.show}, we have ${other.show}",
          tree.srcPos
        )

  def insertAwait(tree: Tree, tpe: Type)(using ctx: Context, tctx: CpsTopLevelContext): Tree = {
    val awaitSym = Symbols.requiredMethod("cps.await")
    val awaitTypeApply = ref(awaitSym).appliedToTypes(List(tctx.monadType, tpe, tctx.monadType))
    val identityConversion = Symbols.requiredMethod("cps.CpsMonadConversion.identityConversion")
    val identityConversionTypeApply = TypeApply(ref(identityConversion), List(TypeTree(tctx.monadType)))
    Apply(
      Apply(awaitTypeApply, List(tree)),
      List(tctx.cpsMonadRef, identityConversionTypeApply)
    ).withSpan(tree.span)
  }

  /** Substitutes the uses of the proxies with changed bindings. A use refers to one proxy, so the record is found by the
    * symbol of the proxy.
    */
  class BindingsTreeMap(records: List[BindingRecord])(using Context, CpsTopLevelContext) extends TreeMap {

    private val recordsByOrigin: Map[Symbol, BindingRecord] =
      records.collect { case r if !r.isInstanceOf[UnchangedBindingRecord] => r.origin.symbol -> r }.toMap

    /** A reference to a proxy: the inliner puts references to proxies into `Inlined(EmptyTree, Nil, proxy)`. */
    private object ProxyRef {
      def unapply(tree: Tree)(using Context): Option[BindingRecord] = tree match
        case Inlined(EmptyTree, Nil, expansion) => unapply(expansion)
        case id: Ident                          => recordsByOrigin.get(id.symbol)
        case _                                  => None
    }

    override def transform(tree: Tree)(using ctx: Context): Tree = {
      val changed = tree match
        case Apply(TypeApply(Select(ProxyRef(record), name), targs), args) if name == StdNames.nme.apply =>
          record.substituteApply(tree, targs, args.map(transform(_)))
        case Apply(Select(ProxyRef(record), name), args) if name == StdNames.nme.apply =>
          record.substituteApply(tree, Nil, args.map(transform(_)))
        case id: Ident =>
          recordsByOrigin.get(id.symbol).flatMap(_.substituteRef(id))
        case _ => None
      changed.getOrElse(super.transform(tree))
    }

  }

  object InlinedAsyncCall {

    def unapply(tree: Inlined)(using Context, CpsTopLevelContext): Option[Tree] = {
      // This can depends from the compiler implementation.
      //  Note, that expected naive Inlined(Apply(TypeApply("async"),...) is not here.
      tree.call match
        case id if (id.symbol == Symbols.requiredClass("cps.macros.Async$")) =>
          tree.expansion match
            case InferAsyncArgMonadApplyCall(tree) =>
              Some(tree)
            case _ =>
              report.warning(s"InlinedAsyncCall/cps.macro.Asygn: unparsed stuff in expansion:${tree.expansion.show}")
              report.warning(s"InlinedAsyncCall/cps.macro.Asygn: unparsed tree:${tree.expansion}")
              //
              Some(tree.expansion)
        case _ => None
    }

  }

  object InferAsyncArgMonadApplyCall {

    def unapply(tree: Tree)(using Context): Option[Tree] = tree match
      case Inlined(call, Nil, expansion) =>
        unapply(expansion)
      case Apply(TypeApply(sel @ Select(obj, method), targs), args) =>
        val monadType = Symbols.requiredClass("cps.CpsMonad")
        val objIsMonad = obj.tpe.baseType(monadType) != NoType
        if (objIsMonad && sel.symbol.name == "apply".toTermName)
          Some(tree)
        else None
      case _ => None

  }

  object ContextLambda {

    def unapply(tree: Tree)(using Context): Option[DefDef] = tree match
      case Inlined(call, Nil, expansion) =>
        unapply(expansion)
      case Block((ddef: DefDef) :: Nil, closure: Closure) if ddef.symbol == closure.meth.symbol =>
        Some(ddef)
      case _ => None

  }

  def apply(inlinedTerm: Inlined, owner: Symbol, nesting: Int)(using Context, CpsTopLevelContext): CpsTree = {
    Log.trace(s"InlinedTransform: inlinedTerm.call=${inlinedTerm.call.show}", nesting)
    Log.trace(s"InlinedTransform: inlinedTerm.call.tree=${inlinedTerm.call}", nesting)
    val retval = inlinedTerm match
      case InlinedAsyncCall(tree) =>
        // by definition of async, which return F[T]
        Log.trace(s"InlinedTransform: inlinedTerm.call handled, result=${inlinedTerm.show}", nesting)
        CpsTree.pure(inlinedTerm, owner, inlinedTerm)
      case _ =>
        if (inlinedTerm.bindings.isEmpty) then
          RootTransform(inlinedTerm.expansion, owner, nesting + 1) // TODO: add inlined to reporting ? .withSpan(inlinedTerm.span)
        else
          withDirectContextBinding(inlinedTerm, owner, nesting) { (optDC, ctx, tctx) =>
            applyNonemptyBindings(inlinedTerm, owner, nesting, optDC)(using ctx, tctx)
          }
    Log.trace(s"InlinedTransform: retval=${retval.show}", nesting)
    retval
  }

  def withDirectContextBinding(inlinedTerm: Inlined, owner: Symbol, nesting: Int)(
      cont: (Option[Tree], Context, CpsTopLevelContext) => CpsTree
  )(using Context, CpsTopLevelContext): CpsTree = {
    // we check obly byInclusingCall,  because if this is existing
    val dcBinding = inlinedTerm.bindings.find {
      case v: ValDef =>
        v.rhs match
          case CpsDirectHelper.ByInclusionCall(_, _, _, _) => true
          case other                                       => CpsTransformHelper.isCpsDirectType(other.tpe.widen)
      case _ => false
    }
    dcBinding match
      case Some(v: ValDef) =>
        v.rhs match
          case CpsDirectHelper.ByInclusionCall(tf, tg, fctx, fgconv) =>
            if (tf.tpe =:= tg.tpe) then
              val nCpsDirectConstructor = CpsDirectHelper.genCpsDirectDefaultConstructor(TypeTree(tf.tpe.widen), fctx, v.rhs.span)
              cont(Some(nCpsDirectConstructor), summon[Context], summon[CpsTopLevelContext])
            else
              val inclusionLammbdaMt = MethodType(List("gctx".toTermName))(
                _ => List(Symbols.requiredClassRef("cps.CpsTryMonadContext").appliedTo(List(tg.tpe.widen))),
                _ => tg.tpe.widen.appliedTo(inlinedTerm.tpe.widen)
              )
              val inclusionLambdaSym = Symbols.newAnonFun(owner, inclusionLammbdaMt)
              val lambda = Closure(
                inclusionLambdaSym,
                tss => {
                  val gctx = tss.head.head
                  // here we will be in G monad, so prepare top-level context for it.
                  val gMonadType = tg.tpe.widen
                  val newTopLevelContext = CpsTopLevelContext(
                    monadType = gMonadType,
                    // cpsMonadValDef = EmptyTree, // TODO: remove cpsMonadValDef from top-level context
                    cpsMonadRef = Select(gctx, "monad".toTermName),
                    cpsDirectOrSimpleContextRef = gctx,
                    optRuntimeAwait = CpsTransformHelper.findRuntimeAwait(gMonadType, inlinedTerm.span),
                    optRuntimeAwaitProvider = CpsTransformHelper.findRuntimeAwaitProvider(gMonadType, inlinedTerm.span),
                    optThrowSupport = CpsTransformHelper.findCpsThrowSupport(gMonadType, inlinedTerm.span),
                    optTrySupport = CpsTransformHelper.findCpsTrySupport(gMonadType, inlinedTerm.span),
                    debugSettings = summon[CpsTopLevelContext].debugSettings,
                    pluginSettings = summon[CpsTopLevelContext].pluginSettings,
                    isBeforeInliner = summon[CpsTopLevelContext].isBeforeInliner
                  )
                  val List(ctx) = tss.head
                  val newContext = summon[Context].withOwner(inclusionLambdaSym)
                  val nCpsDirectArg = CpsDirectHelper.genCpsDirectDefaultConstructor(TypeTree(tg.tpe), ctx, v.rhs.span)
                  val internalCpsTreeOldOwner = cont(Some(nCpsDirectArg), newContext, newTopLevelContext)
                  {
                    given Context = newContext
                    given CpsTopLevelContext = newTopLevelContext
                    val internalCpsTree = internalCpsTreeOldOwner.changeOwner(inclusionLambdaSym)
                    val nRhs = internalCpsTree.asyncKind match
                      case AsyncKind.Sync => internalCpsTree.transformed
                      case AsyncKind.Async(internalKind) =>
                        if (internalKind != AsyncKind.Sync) then
                          throw CpsTransformException(
                            "Unsupported internal kind for inline direct context function",
                            inlinedTerm.srcPos
                          )
                        else internalCpsTree.transformed
                      case AsyncKind.AsyncLambda(internalKind) =>
                        internalCpsTree.unpure match
                          case Some(tree) => CpsTree.pure(inlinedTerm, inclusionLambdaSym, tree).transformed
                          case None       =>
                            // note, that if uboure exists, we already exploer one, so here is only lambda-s without unpure
                            throw CpsTransformException(
                              "Lambda result of inline direct context function is not supported yet",
                              inlinedTerm.srcPos
                            )
                    nRhs
                  }
                }
              )
              val converted = CpsDirectHelper.genConventionCall(fctx, fgconv, inlinedTerm.tpe.widen, lambda, inlinedTerm.span)
              CpsTree.impure(inlinedTerm, owner, converted, AsyncKind.Sync)
          case other =>
            cont(None, summon[Context], summon[CpsTopLevelContext])
      case Some(other) =>
        throw CpsTransformException(
          s"Only valdefs expected as direct context argument of inline direct context function, we have ${other}",
          other.srcPos
        )
      case _ =>
        cont(None, summon[Context], summon[CpsTopLevelContext])
  }

  def applyNonemptyBindings(inlinedTerm: Inlined, owner: Symbol, nesting: Int, optDCConstructor: Option[Tree])(using
      Context,
      CpsTopLevelContext
  ): CpsTree = {
    Log.trace(
      s"InlineTransform.applyNonEmptyBindings: inlinedTerm=${inlinedTerm.show} owner=${owner}(${owner.id}), contextOwner=${summon[Context].owner}, bindings.size=${inlinedTerm.bindings.length}",
      nesting
    )

    // transform async binder variables in the form
    // when v is Async(_) [not lambda]
    //   block(v'=cpsTransformed(v),Inlined(...[change v to v']..  ) )
    //   (or,   cpsTransformed(v).flatMap(v' => cpsTransformed(Inlined(...[change v to v']..  )) )
    // when v is asyncLambda:
    //   block(v'=cpsTransformed(v),Inlined(...[change v.apply to v'.apply if this is possible]..  ) )
    // where statements in block are bindings.
    //
    // The special case is a call of inline direct context functions.
    // If case, when the type of direct context is the same as
    // TODO: implement
    //   Now we just check that there are no async bindings in inlined term.
    val records = inlinedTerm.bindings.map { b =>
      b match {
        case v: ValDef =>
          v.rhs match
            case CpsDirectHelper.ByInclusionCall(tf, tg, fctx, fgconv) =>
              optDCConstructor match
                case Some(dc) =>
                  val newValDef = cpy.ValDef(v)(rhs = dc.changeOwner(owner, v.symbol))
                  SyncChangedBindingRecord(v, newValDef)
                case None =>
                  throw CpsTransformException(s"Internal error: no direct context constructor", v.srcPos)
            // direct context which is not by inclusion will go into AsyncKind.Sync branch
            case _ =>
              //  doesm not change symbol of v.
              //   TODO:  add flag to generate new symbol when we need to gnerate a new function.
              val cpsed =
                RootTransform(v.rhs, v.symbol, nesting + 1)(using summon[Context].withOwner(v.symbol), summon[CpsTopLevelContext])
              cpsed.asyncKind match
                case AsyncKind.Sync =>
                  if (cpsed.isOriginEqSync) then UnchangedBindingRecord(v)
                  else SyncChangedBindingRecord(v, cpy.ValDef(v)(rhs = cpsed.unpure.get))
                case AsyncKind.Async(internal) =>
                  // TODO: check that v can be inline and generate new record for inl
                  if (v.symbol.flags.is(Flags.Inline)) then
                    throw CpsTransformException(s"inline valdefs are not supported in inlined bindings yet [in TODO]", v.srcPos)
                  // the transformed right part is the source of map / flatMap in `owner`, not in the proxy (#191)
                  val cpsedInOwner = cpsed.changeOwner(owner)
                  val adoptedValDefChange = adoptTailToInternalKind(v, owner, cpsedInOwner, internal)
                  AsyncChangedBindingRecord(v, cpsedInOwner, adoptedValDefChange)
                case k @ AsyncKind.AsyncLambda(bodyKind) =>
                  val adoptedValDefChange = adoptTailToInternalKind(v, owner, cpsed, k)
                  AsyncChangedBindingRecord(v, cpsed, adoptedValDefChange)
        case d: DefDef if d.paramss.isEmpty =>
          // the proxy of a by-name parameter
          val cpsed =
            RootTransform(d.rhs, d.symbol, nesting + 1)(using summon[Context].withOwner(d.symbol), summon[CpsTopLevelContext])
          cpsed.asyncKind match
            case AsyncKind.Sync =>
              if (cpsed.isOriginEqSync) then UnchangedBindingRecord(d)
              else SyncChangedBindingRecord(d, cpy.DefDef(d)(rhs = cpsed.unpure.get))
            case kind =>
              kind match
                case AsyncKind.Async(internal) if internal != AsyncKind.Sync =>
                  throw CpsTransformException(
                    s"a by-name argument of an inline method with the async kind ${kind} is not supported",
                    d.rhs.srcPos
                  )
                case _ =>
              val newName = (d.name.toString + "$async").toTermName
              val newSym =
                Symbols.newSymbol(owner, newName, Flags.Method | Flags.Synthetic, ExprType(cpsed.transformedType.widen))
              val newDef = DefDef(newSym, cpsed.transformed.changeOwner(cpsed.owner, newSym))
              AsyncDefBindingRecord(d, newDef, kind, cpsed.valueType)
        case _ =>
          throw new CpsTransformException(
            s"only valdefs and defs without parameters are supported in inlined bindings, we have ${b}",
            b.srcPos
          )
      }
    }

    val bindingsTreeMap = new BindingsTreeMap(records)
    // the owner of closures, which are created for references to proxies
    val changedExpansion = bindingsTreeMap.transform(inlinedTerm.expansion)(using summon[Context].withOwner(owner))

    val newBindings = records.flatMap(_.newBinding).map { b =>
      b.changeOwner(b.symbol.owner, owner)
    }

    val cpsedExpansion = RootTransform(changedExpansion, owner, nesting + 1)

    val bindingsChanged = records.exists {
      case _: UnchangedBindingRecord => false
      case _                         => true
    }

    def syncInlined(unpureExpansion: Tree): CpsTree =
      if (cpsedExpansion.isOriginEqSync && !bindingsChanged) then CpsTree.unchangedPure(inlinedTerm, owner)
      else CpsTree.pure(inlinedTerm, owner, Inlined(inlinedTerm.call, newBindings, unpureExpansion))

    val newInlined = cpsedExpansion.asyncKind match
      case AsyncKind.Sync =>
        syncInlined(cpsedExpansion.unpure.get)
      case AsyncKind.Async(v) =>
        CpsTree.impure(inlinedTerm, owner, Inlined(inlinedTerm.call, newBindings, cpsedExpansion.transformed), v)
      case AsyncKind.AsyncLambda(internalKind) =>
        cpsedExpansion.unpure match
          case Some(unpureLambda) =>
            // a lambda with a sync body is a sync value: async bindings are mapped to it (#191)
            syncInlined(unpureLambda)
          case None =>
            Log.trace(s"InlineTransform: newInlined ", nesting)
            val newTerm = Inlined(inlinedTerm.call, newBindings, cpsedExpansion.transformed)
            CpsTree.opaqueAsyncLambda(inlinedTerm, owner, newTerm, internalKind)
            // InlinedCpsTree(inlinedTerm,owner,newBindings,cpsedExpansion)

    val prefixedInlined = records.foldRight(newInlined) { (r, acc) =>
      r.generateFlatMap(acc, owner).getOrElse(acc)
    }

    Log.trace(s"InlineTransform, prefixedInlined: ${prefixedInlined.show}, owner=${prefixedInlined.owner}", nesting)

    prefixedInlined
  }

}
