package cps.plugin

import scala.annotation.tailrec

import dotty.tools.dotc.*
import core.*
import core.Decorators.*
import core.Contexts.*
import core.Names.*
import core.Symbols.*
import core.Types.*
import dotty.tools.dotc.util.SrcPos
import ast.tpd.*

case class TermWithIncorrectOwner(term: Tree, expectedOwner: Symbol, actualOwner: Symbol)

object TransformUtil {

  def substParams(term: Tree, input: List[ValDef], output: List[Tree])(using Context): Tree = {
    val map = (input zip output).foldLeft(Map.empty[Symbol, Tree]) { (s, e) =>
      val (vd, t) = e
      s.updated(vd.symbol, t)
    }
    substParamsMap(term, map)
  }

  /** Substitute the symbols from `map` in `term` by the trees from `map`, also in the types of all trees.
    *
    * The substitution is done by TreeTypeMap: references to the symbols are replaced by the trees, and the symbols in types by the
    * types of the trees. TreeTypeMap changes the types of all trees, including patterns, and gives new symbols to the local
    * definitions whose types change (as `val c = n.children` with type `(n.Child, n.Child)` for a substituted lambda parameter
    * `n`, https://github.com/dotty-cps-async/dotty-cps-async/issues/150).
    */
  def substParamsMap(term: Tree, map: Map[Symbol, Tree])(using Context): Tree = {
    if (map.isEmpty) then term
    else
      val from = map.keys.toList
      val to = from.map(sym => map(sym).tpe)
      new ast.TreeTypeMap(
        typeMap = _.subst(from, to),
        treeMap = {
          case tree: Ident if tree.isTerm && map.contains(tree.symbol) =>
            val value = map(tree.symbol)
            if (value.span.exists) then value else value.withSpan(tree.span)
          case tree => tree
        }
      ).apply(term)
  }

  /** Method type of a lambda rebuilt from a lambda with the parameters `params`: references to these parameters in `paramTypes`
    * and `resultType` (types of the original body, as `n.Child` for a parameter `n`) become the parameters of the new method
    * type, as in the body after [[substParams]] (https://github.com/dotty-cps-async/dotty-cps-async/issues/150).
    */
  def lambdaMethodType(
      params: List[ValDef],
      paramTypes: List[Type],
      resultType: Type,
      companion: MethodTypeCompanion = MethodType
  )(using Context): MethodType = {
    val syms = params.map(_.symbol)
    companion(params.map(_.name))(
      mt => paramTypes.map(_.subst(syms, mt.paramRefs)),
      mt => resultType.subst(syms, mt.paramRefs)
    )
  }

  /** @param paramTypes
    *   the types of the parameters, by default their widened declared types
    */
  def makeLambda(
      params: List[ValDef],
      resultType: Type,
      owner: Symbol,
      body: Tree,
      bodyOwner: Symbol,
      paramTypes: Option[List[Type]] = None
  )(using Context): Block = {
    val mt = lambdaMethodType(params, paramTypes.getOrElse(params.map(_.tpe.widen)), resultType)
    val meth = Symbols.newAnonFun(owner, mt)
    val retval = Closure(
      meth,
      tss => {
        TransformUtil.substParams(body, params, tss.head).changeOwner(bodyOwner, meth)
      }
    )
    retval
  }

  /** Is the tree a match, possibly in braces: the form, from which `ExpandSAMs.partialFunRHS` takes the cases of a partial
    * function (other body is wrapped into `case _ =>` there, so it is defined everywhere).
    */
  @tailrec
  def isTopMatch(tree: Tree)(using Context): Boolean =
    tree match
      case m: Match          => true
      case Block(Nil, inner) => isTopMatch(inner)
      case _                 => false

  /** Apply `f` to the body of each case of the top match (see `isTopMatch`); None if the tree is not a top match.
    */
  def mapTopMatchCases(tree: Tree)(f: Tree => Tree)(using Context): Option[Tree] =
    tree match
      case m: Match =>
        Some(cpy.Match(m)(m.selector, m.cases.map(cd => cpy.CaseDef(cd)(body = f(cd.body)))))
      case Block(Nil, inner) => mapTopMatchCases(inner)(f)
      case _                 => None

  /** `widen`, which works also inside an inferred (soft) union: the type of `if` / `match` with literals (`1 | 2` is `Int`). A
    * union, which is written by the user (`"a" | "b"`), is left as it is, as by `widen`.
    */
  def realWiden(tpe: Type)(using Context): Type =
    tpe match
      case tpeOr @ OrType(tp1, tp2) if tpeOr.isSoft =>
        val tp1w = realWiden(tp1)
        val tp2w = realWiden(tp2)
        if (tp1w eq tp1) && (tp2w eq tp2) then tpe
        else OrType.make(tp1w, tp2w, tpeOr.isSoft)
      case _ => tpe.widen

  /** find all definitions in the tree, and return list of pairs (definition, owner)
    */
  def collectDefOwners(tree: Tree)(using Context): List[(Symbol, Symbol)] = {
    val gather = new TreeAccumulator[List[(Symbol, Symbol)]] {
      def apply(x: List[(Symbol, Symbol)], tree: Tree)(using Context): List[(Symbol, Symbol)] =
        tree match
          case tree: DefTree =>
            ((tree.symbol, tree.symbol.owner)) :: x
          case _ =>
            foldOver(x, tree)
    }
    gather(Nil, tree)
  }

  def methodTypeFromFunctionType(candidate: Type, srcPos: SrcPos)(using Context): Option[MethodType] = {
    candidate match
      case mt: MethodType =>
        Some(mt)
      case AppliedType(tycon, targs) if (defn.isFunctionSymbol(tycon.typeSymbol)) =>
        val paramNames = (1 to targs.length - 1).map(i => ("arg" + i).toTermName).toList
        val paramTypes = targs.dropRight(1)
        val resultType = targs.last
        Some(MethodType(paramNames)(_ => paramTypes, _ => resultType))
      case _ =>
        if (candidate.baseType(defn.Function0).exists) then Some(MethodType(Nil)(x => Nil, x => candidate))
        else if (candidate.baseType(defn.Function1).exists) then
          val fun = candidate.baseType(defn.Function1)
          fun match
            case AppliedType(tycon, targs) if defn.isFunctionSymbol(tycon.typeSymbol) =>
              methodTypeFromFunctionType(fun, srcPos)
            case _ =>
              None
        else if (candidate.baseType(defn.Function2).exists) then
          val fun = candidate.baseType(defn.Function2)
          fun match
            case AppliedType(tycon, targs) if defn.isFunctionSymbol(tycon.typeSymbol) =>
              methodTypeFromFunctionType(fun, srcPos)
            case _ =>
              None
        else
          val maxArity = 22
          var found = false
          var i = 3
          var fun: Type = NoType
          while (!found && i < maxArity) {
            if (candidate.baseType(defn.FunctionSymbol(i)).exists) then
              val fun = candidate.baseType(defn.FunctionSymbol(i))
              found = true
            i = i + 1
          }
          if (found) then
            fun match
              case at: AnnotatedType => methodTypeFromFunctionType(at.parent, srcPos)
              case rt: RefinedType   => methodTypeFromFunctionType(rt.parent, srcPos)
              case AppliedType(tycon, targs) if defn.isFunctionSymbol(tycon.typeSymbol) =>
                methodTypeFromFunctionType(fun, srcPos)
              case _ =>
                throw CpsTransformException(s"internal error: $fun expected to be AppliedType", srcPos)
          else None
  }

  def findSubtermWithOwner(tree: Tree, owner: Symbol, reportWarnings: Boolean = false)(using Context): Option[Tree] = {
    val finder = new TreeAccumulator[Option[Tree]] {
      def apply(x: Option[Tree], tree: Tree)(using Context): Option[Tree] =
        if (x.isDefined) then x
        else
          tree match
            case xi: Ident if xi.symbol.maybeOwner.exists =>
              if (xi.symbol == owner) then
                if (reportWarnings) then report.warning(s"found ident $xi with direct old owner ${owner} ", tree.srcPos)
                Some(tree)
              else {
                findIndirectOwner(xi.symbol, owner, Nil) match
                  case Some(path) =>
                    if (reportWarnings) then report.warning(s"found ident with indirect owner, path=${path}", tree.srcPos)
                    Some(tree)
                  case None =>
                    foldOver(x, tree)
              }
            case _ =>
              if (tree.symbol.maybeOwner == owner) then Some(tree)
              else
                findIndirectOwner(tree.symbol.maybeOwner, owner, Nil) match
                  case Some(path) =>
                    if reportWarnings then
                      report.warning(
                        s"found tree with indirect old owner, path=${path.reverse.map(s => s"${s}(${s.hashCode()})").mkString("->")}",
                        tree.srcPos
                      )
                    Some(tree)
                  case None =>
                    foldOver(x, tree)

      def findIndirectOwner(x: Symbol, mbOwner: Symbol, path: List[Symbol]): Option[List[Symbol]] = {
        if (x == mbOwner) then Some(x :: path)
        else if (!x.maybeOwner.exists) then None
        else findIndirectOwner(x.maybeOwner, mbOwner, x :: path)
      }

    }
    finder(None, tree)
  }

  def findSubtermWithOtherOwner(tree: Tree, owner: Symbol)(using Context): Option[Tree] = {
    val finder = new TreeAccumulator[Option[Tree]] {

      def checkOwner(x: Symbol, owner: Symbol)(using Context): Boolean = {
        if (x.owner == owner) {
          true
        } else if (x.owner.isWeakOwner) {
          checkOwner(x.owner, owner)
        } else if (owner.isWeakOwner) {
          checkOwner(x, owner.owner)
        } else {
          false
        }
      }

      def apply(x: Option[Tree], tree: Tree)(using Context): Option[Tree] =
        if (x.isDefined) then x
        else
          tree match
            case xdef: MemberDef =>
              if (!checkOwner(xdef.symbol, owner)) then Some(tree)
              else x
            case _ =>
              foldOver(x, tree)
    }
    finder(None, tree)
  }

  case class IncorrectOwnerRecord(
      contextOwner: Symbol,
      expectedOwner: Symbol,
      realOwner: Symbol,
      tree: Tree
  )

  def findFirstSubtermWithIncorrectOwner(tree: Tree, topOwner: Symbol)(using Context): Option[IncorrectOwnerRecord] = {

    val finder = new TreeAccumulator[(Symbol, Option[IncorrectOwnerRecord])] {

      def checkOwner(x: Symbol, owner: Symbol)(using Context): Boolean = {
        if (x.owner == owner) {
          true
        } else if (x.owner.isWeakOwner) {
          checkOwner(x.owner, owner)
        } else if (owner.isWeakOwner) {
          checkOwner(x, owner.owner)
        } else {
          false
        }
      }

      def apply(x: (Symbol, Option[IncorrectOwnerRecord]), tree: Tree)(using Context): (Symbol, Option[IncorrectOwnerRecord]) =
        if (x._2.nonEmpty) then x
        else
          tree match
            case xdef: MemberDef =>
              if (!checkOwner(xdef.symbol, summon[Context].owner)) then
                ((x._1, Some(IncorrectOwnerRecord(summon[Context].owner, x._1, tree.symbol.owner, tree))))
              else if (summon[Context].owner != x._1) then
                ((x._1, Some(IncorrectOwnerRecord(summon[Context].owner, x._1, tree.symbol.owner, tree))))
              else
                xdef match
                  case xDefDef: DefDef =>
                    foldOver((xDefDef.symbol, None), xDefDef.rhs)(using summon[Context].withOwner(xDefDef.symbol))
                  case xValDef: ValDef =>
                    foldOver((xValDef.symbol, None), xValDef.rhs)(using summon[Context].withOwner(xValDef.symbol))
                  case xTypeDef: TypeDef =>
                    foldOver((xTypeDef.symbol, None), xTypeDef.rhs)(using summon[Context].withOwner(xTypeDef.symbol))
                  case other =>
                    throw CpsTransformException("MemberDef but not DefDef, ValDef or TypeDef", other.sourcePos)
            case _ =>
              if (x._1 != summon[Context].owner) then
                val realOwner = if (tree.symbol.exists) then tree.symbol.owner else NoSymbol
                (x._1, Some(IncorrectOwnerRecord(summon[Context].owner, x._1, realOwner, tree)))
              else foldOver(x, tree)
    }
    finder((topOwner, None), tree)._2
  }

  final val COMMA = ","

}
