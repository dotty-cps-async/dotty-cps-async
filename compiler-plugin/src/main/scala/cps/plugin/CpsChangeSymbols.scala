package cps.plugin

import dotty.tools.dotc.ast.*
import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.core.*
import dotty.tools.dotc.core.Constants.*
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.core.Denotations.*
import dotty.tools.dotc.core.Definitions.*
import dotty.tools.dotc.core.DenotTransformers.SymTransformer
import dotty.tools.dotc.core.Phases.{firstTransformPhase, inliningPhase, postTyperPhase}
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.TypeErasure.ErasedValueType
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.{CompilationUnit, report}
import dotty.tools.dotc.transform.{Erasure, PureStats, VCElideAllocations}
//import dotty.tools.dotc.transform.TypeUtils.*
import dotty.tools.dotc.plugins.PluginPhase

trait CpsChangeSymbols {

  this: PhaseChangeSymbolsAndRemoveScaffolding =>

  /** Change symbols of direct context functions.
    *
    *  F: (args, include given CpsDirect[F]):T
    *  =>
    *  F: (args, include given CpsDirect[F]): F[T]
    */
  override def transformSym(sym: SymDenotations.SymDenotation)(using Context): SymDenotations.SymDenotation = {
    selectedNodes.getDefDefRecord(sym.symbol) match
      case Some(selectRecord) =>
        // we have erased type in sym.info
        //  normal full type saced
        val monadType = selectRecord.monadType
        if (selectRecord.monadType == NoType) {
          report.error(s"monadType is NoType for ${sym.symbol.show}", sym.symbol.srcPos)
          throw CpsTransformException(s"monadType is NoType for ${sym.symbol.show}", sym.symbol.srcPos)
        }
        try
          val ntp = CpsTransformHelper.cpsTransformedErasedType(sym.info, monadType, sym.symbol.srcPos)
          selectRecord.changedType = ntp
          val retval = sym.copySymDenotation(info = ntp)
          retval
        catch
          case ex: CpsTransformException =>
            ex.printStackTrace()
            report.error(ex.message, ex.pos)
            throw ex
            // sym
      case None =>
        unselectedDirectMonadType(sym) match
          case Some(monadType) =>
            val ntp = CpsTransformHelper.cpsTransformedErasedType(sym.info, monadType, sym.symbol.srcPos)
            sym.copySymDenotation(info = ntp)
          case None =>
            sym
  }

  /** The monad type of a direct-style method which is not in `selectedNodes`: a method of another compilation unit, or a
    * copy of a selected local method (`TreeTypeMap` creates new symbols for the local definitions of a tree when it changes
    * their owner, as when the plugin builds a new lambda from a lambda body). The monad type is the argument of the
    * `CpsTransformed[F]` annotation, which the select phase sets (and which is copied with the symbol); for a method without
    * it, from its `CpsDirect` context parameter.
    */
  def unselectedDirectMonadType(sym: SymDenotations.SymDenotation)(using Context): Option[Type] = {
    sym.info match
      case mt0: MethodOrPoly
          if (!sym.isAnonymousFunction && !sym.hasAnnotation(Symbols.requiredClass("cps.plugin.annotation.CpsNotChange"))) =>
        cpsTransformedAnnotationMonadType(sym).orElse {
          val timeTravelContext = summon[Context].fresh.setPhase(firstTransformPhase)
          val cpsDirectSym = CpsTransformHelper.cpsDirectAliasSymbol(using timeTravelContext)
          val oldSym = sym.current(using timeTravelContext)
          oldSym.info match
            case mtf: MethodOrPoly =>
              findCpsDirectContextInParamss(oldSym.symbol, mtf, timeTravelContext).map { contextParamType =>
                CpsTransformHelper.extractMonadType(contextParamType, cpsDirectSym, oldSym.symbol.srcPos)(using timeTravelContext)
              }
            case _ =>
              None
        }
      case _ =>
        None
  }

  /** `F` of the `CpsTransformed[F]` annotation of `sym`, if any. */
  def cpsTransformedAnnotationMonadType(sym: SymDenotations.SymDenotation)(using Context): Option[Type] = {
    if (sym.annotations.isEmpty) then None
    else
      sym.getAnnotation(Symbols.requiredClass("cps.plugin.annotation.CpsTransformed")).map { annot =>
        annot.tree match
          case Apply(TypeApply(_, List(monadType)), _) => monadType.tpe
          case other =>
            throw CpsTransformException(s"Unexpected CpsTransformed annotation: ${other.show}", sym.symbol.srcPos)
      }
  }

  def findCpsDirectContextInParamss(
      sym: Symbol,
      mtf: MethodOrPoly,
      timeTravelContext: Context
  )(using ctx: Context): Option[Type] = {
    mtf match
      case pt: PolyType =>
        pt.resType match
          case mtf1: MethodOrPoly =>
            findCpsDirectContextInParamss(sym, mtf1, timeTravelContext)
          case _ =>
            None
      case mt: MethodType =>
        val firstFound: Option[Type] =
          if (!mt.isContextualMethod && !mt.isImplicitMethod) then None
          else mt.paramInfos.find(t => CpsTransformHelper.isCpsDirectType(t, debug = true)(using timeTravelContext))
        val paramFound = firstFound.orElse {
          mtf.resType match
            case mt: MethodOrPoly =>
              findCpsDirectContextInParamss(sym, mt, timeTravelContext)
            case _ => None
        }
        paramFound
  }

}
