package cps.plugin.forest

import cps.plugin.*
import dotty.tools.dotc.*
import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.core.*
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.Types.*

object AssignTransform {

  def apply(term: Assign, owner: Symbol, nesting: Int)(using Context, CpsTopLevelContext): CpsTree = {
    lhsQualifier(term.lhs) match
      case Some(qualifier) =>
        val lhsQual = RootTransform(qualifier, owner, nesting + 1)
        lhsQual.asyncKind match
          case AsyncKind.Sync =>
            // the qualifier can be changed (e.g. contains an unshifted lambda), but stay sync
            val qual = lhsQual.unpure.get
            val cpsRhs = RootTransform(term.rhs, owner, nesting)
            cpsRhs.asyncKind match
              case AsyncKind.Async(_) if QualifierBinding.needsBinding(qual) =>
                // the qualifier is evaluated before the right part: `{ val q = qual; rhs.map(x => q.f = x) }`.
                val qualValDef = QualifierBinding.valDef(qual, "xQualAssign", qualifier.span, owner)
                val lhs = ref(qualValDef.symbol).select(term.lhs.symbol).withSpan(term.lhs.span)
                QualifierBinding.withBinding(term, owner, qualValDef, lhsSyncAssign(term, lhs, cpsRhs, owner))
              case AsyncKind.Async(_) if QualifierBinding.nullChecks(qual).nonEmpty =>
                // a pure qualifier stays: the references it selects from are checked before the right part
                val lhs = if (qual eq qualifier) then term.lhs else qual.select(term.lhs.symbol).withSpan(term.lhs.span)
                QualifierBinding
                  .nullChecks(qual)
                  .foldRight(lhsSyncAssign(term, lhs, cpsRhs, owner))((check, next) =>
                    QualifierBinding.withBinding(term, owner, check, next)
                  )
              case _ =>
                val lhs = if (qual eq qualifier) then term.lhs else qual.select(term.lhs.symbol).withSpan(term.lhs.span)
                lhsSyncAssign(term, lhs, cpsRhs, owner)
          case AsyncKind.Async(internalKind) =>
            lhsSelectAsyncAssign(term, term.lhs.symbol, lhsQual, owner, nesting)
          case AsyncKind.AsyncLambda(body) =>
            throw CpsTransformException(s"Can't assign sync value to async lambda", term.srcPos)
      case None =>
        val cpsLhs = RootTransform(term.lhs, owner, nesting)
        cpsLhs.asyncKind match
          case AsyncKind.Sync =>
            lhsSyncAssign(term, term.lhs, RootTransform(term.rhs, owner, nesting), owner)
          case AsyncKind.Async(internalKind) =>
            throw CpsTransformException(s"Impossible: async assignmebt which is not select, $cpsLhs", term.srcPos)
          case AsyncKind.AsyncLambda(body) =>
            throw CpsTransformException(s"Can't assign value to async lambda", term.srcPos)
  }

  /** The qualifier of the left part: of a selection, or the term path of an imported member (`import O.*; n = ...`). */
  private def lhsQualifier(lhs: Tree)(using Context): Option[Tree] =
    lhs match
      case sel: Select => Some(sel.qualifier)
      case id: Ident   => QualifierBinding.importedQualifier(id)
      case _           => None

  /** The declared type of the assigned variable, as seen from the qualifier: one step (`var cur: a.type` gives `a.type`). */
  private def declaredType(lhs: Tree)(using Context): Type =
    lhs.tpe match
      case tr: TermRef => tr.underlying
      case other       => other.widen

  def lhsSyncAssign(term: Assign, lhs: Tree, cpsRhs: CpsTree, owner: Symbol)(using Context, CpsTopLevelContext): CpsTree = {
    cpsRhs.asyncKind match
      case AsyncKind.Sync =>
        val rhs = cpsRhs.unpure.get
        if ((rhs eq term.rhs) && (lhs eq term.lhs)) then CpsTree.unchangedPure(term, owner)
        else CpsTree.pure(term, owner, Assign(lhs, rhs).withSpan(term.span))
      case AsyncKind.Async(internalKind) =>
        val cpsValue = cpsRhs.withExpectedType(declaredType(lhs))
        val sym = newSymbol(owner, "xAssign".toTermName, Flags.EmptyFlags, cpsValue.valueType, Symbols.NoSymbol)
        val valDef = ValDef(sym.asTerm, EmptyTree)
        val nAssign = Assign(lhs, ref(sym)).withSpan(term.span)
        MapCpsTree(term, owner, cpsValue, MapCpsTreeArgument(Some(valDef), CpsTree.unchangedPure(nAssign, owner)))
      case AsyncKind.AsyncLambda(body) =>
        throw CpsTransformException(s"Can't assign async lambda", term.srcPos)
  }

  def lhsSelectAsyncAssign(term: Assign, lhsSym: Symbol, lhsQual: CpsTree, owner: Symbol, nesting: Int)(using
      Context,
      CpsTopLevelContext
  ): CpsTree = {
    val qualSym = newSymbol(owner, "xQualAssign".toTermName, Flags.EmptyFlags, lhsQual.valueType, NoSymbol)
    val qualValDef = ValDef(qualSym.asTerm, EmptyTree)
    val cpsRhs = RootTransform(term.rhs, owner, nesting)
    cpsRhs.asyncKind match
      case AsyncKind.Sync =>
        val nAssign = Assign(
          ref(qualSym).select(lhsSym).withSpan(term.lhs.span),
          cpsRhs.unpure.get
        ).withSpan(term.span)
        MapCpsTree(term, owner, lhsQual, MapCpsTreeArgument(Some(qualValDef), CpsTree.pure(term, owner, nAssign)))
      case AsyncKind.Async(internalKind) =>
        val lhs = ref(qualSym).select(lhsSym).withSpan(term.lhs.span)
        val cpsValue = cpsRhs.withExpectedType(declaredType(lhs))
        val rhsSym = newSymbol(owner, "xAssign".toTermName, Flags.EmptyFlags, cpsValue.valueType, NoSymbol)
        val rhsValDef = ValDef(rhsSym, EmptyTree)
        val nAssign = Assign(lhs, ref(rhsSym)).withSpan(term.span)
        FlatMapCpsTree(
          term,
          owner,
          lhsQual,
          FlatMapCpsTreeArgument(
            Some(qualValDef),
            MapCpsTree(term, owner, cpsValue, MapCpsTreeArgument(Some(rhsValDef), CpsTree.unchangedPure(nAssign, owner)))
          )
        )
      case AsyncKind.AsyncLambda(bodyKind) =>
        throw CpsTransformException(s"Can't assign async lambda", term.srcPos)
  }

}
