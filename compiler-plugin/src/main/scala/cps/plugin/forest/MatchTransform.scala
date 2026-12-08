package cps.plugin.forest

import dotty.tools.dotc.*
import ast.tpd.*
import core.*
import core.Contexts.*
import core.Types.*
import core.Decorators.*
import core.Symbols.*

import cps.plugin.*
import cps.plugin.forest.cases.*

object MatchTransform {

  def apply(term: Match, owner: Symbol, nesting: Int)(using Context, CpsTopLevelContext): CpsTree = {
    Log.trace(s"MatchTransform, term=${term.show}", nesting)
    term match
      case Match(selector, cases) =>
        val selectorCps = RootTransform(selector, owner, nesting + 1)
        val casesCps = CpsCases.create(cases, owner, nesting + 1)
        val casesAsyncKind = casesCps.collectAsyncKind
        def casesPrepared: List[CaseDef] =
          val retval = casesCps.transformedCaseDefs(casesAsyncKind, term.tpe, nesting)
          Log.trace("MathTransform, casesPrepared: " + retval.map(_.show).mkString("\n"), nesting)
          retval
        // async cases are put into the monad when the match is built, with the type, which is required where it is used
        def asyncCases: List[CpsCaseDef] =
          casesCps.typeAlignedCases(casesAsyncKind, term.tpe)
        val retval = selectorCps.asyncKind match
          case AsyncKind.Sync =>
            // the selector can be changed (e.g. contains an unshifted lambda), but stay sync
            if (casesAsyncKind == AsyncKind.Sync && casesCps.unchanged && selectorCps.isOriginEqSync) then
              CpsTree.unchangedPure(term, owner)
            else
              val selectorPrepared = selectorCps.unpure.get
              casesAsyncKind match
                case AsyncKind.Sync =>
                  CpsTree.pure(term, owner, Match(selectorPrepared, casesPrepared).withSpan(term.span))
                case AsyncKind.Async(internalKind) =>
                  MatchCpsTree(term, owner, owner, selectorPrepared, asyncCases, internalKind)
                case AsyncKind.AsyncLambda(bodyKind) =>
                  CpsTree.opaqueAsyncLambda(term, owner, Match(selectorPrepared, casesPrepared).withSpan(term.span), bodyKind)
          case AsyncKind.Async(internalKind) =>
            val nSym =
              Symbols.newSymbol(owner, "xMathSelect".toTermName, Flags.EmptyFlags, selectorCps.valueType, Symbols.NoSymbol)
            val nValDef = ValDef(nSym).withSpan(selector.span)
            val nSelector = restoreUncheckedAnnotations(selector, ref(nSym))
            casesAsyncKind match
              case AsyncKind.Sync =>
                MapCpsTree(
                  term,
                  owner,
                  selectorCps,
                  MapCpsTreeArgument(Some(nValDef), CpsTree.pure(term, owner, Match(nSelector, casesPrepared)))
                )
              case AsyncKind.Async(internalKind2) =>
                FlatMapCpsTree(
                  term,
                  owner,
                  selectorCps,
                  FlatMapCpsTreeArgument(Some(nValDef), MatchCpsTree(term, owner, owner, nSelector, asyncCases, internalKind2))
                )
              case AsyncKind.AsyncLambda(bodyKind) =>
                MapCpsTree(
                  term,
                  owner,
                  selectorCps,
                  MapCpsTreeArgument(Some(nValDef), CpsTree.impure(term, owner, Match(nSelector, casesPrepared), casesAsyncKind))
                )
          case AsyncKind.AsyncLambda(internalKind) =>
            throw CpsTransformException("AsyncLambda as selector of match statement is not supported", term.srcPos)
        Log.trace(s"MatchTransform, retval=${retval.show}", nesting)
        retval
      case null =>
        throw CpsTransformException("Match term expected", term.srcPos)
  }

  /** Restore annotations of the origin selector type, which disable exhaustivity checking (`@unchecked` and
    * `@RuntimeChecked`, added by `.runtimeChecked`), on the new selector, as typer does for irrefutable patterns.
    */
  private def restoreUncheckedAnnotations(origin: Tree, nSelector: Tree)(using Context): Tree = {
    val annots = uncheckedAnnotations(origin.tpe)
    if (annots.isEmpty) then nSelector
    else
      val tpe = annots.foldRight(nSelector.tpe.widen)((annot, tp) => AnnotatedType(tp, annot))
      Typed(nSelector, TypeTree(tpe, inferred = true)).withSpan(origin.span)
  }

  private def uncheckedAnnotations(tpe: Type)(using Context): List[Annotations.Annotation] =
    tpe.stripTypeVar match
      case AnnotatedType(underlying, annot) =>
        val rest = uncheckedAnnotations(underlying)
        if (annot.matches(defn.UncheckedAnnot) || annot.matches(defn.RuntimeCheckedAnnot)) then annot :: rest else rest
      case _ => Nil

}
