package dotty.tools.dotc
package transform

import core._
import Contexts._
import DenotTransformers.SymTransformer
import Flags._
import SymDenotations._
import Symbols._
import Types.Type
import MegaPhase.MiniPhase
import ast.tpd
import dotty.tools.dotc.core.StdNames.str

class PruneInlineTraits extends MiniPhase with SymTransformer { thisTransform =>
  import tpd._
  import PruneInlineTraits._

  override def phaseName: String = PruneInlineTraits.name

  override def description: String = PruneInlineTraits.description
  override def transformSym(sym: SymDenotation)(using Context): SymDenotation = {
    if isEraseable(sym) then 
      sym.copySymDenotation(initFlags = sym.flags | Deferred)
    else if sym.isInlineTrait then
      sym.copySymDenotation(initFlags = sym.flags | PureInterface | NoInits, info = prunedInfo(sym))
    else if isMemberClassOfInlineTrait(sym.symbol) then
      // The original of a member class is left behind as an abstract skeleton that is extended by the copies
      // in the inline receivers (see `Inlines.InlineParentTrait.inlinedClassDefs`)
      val flags = if sym.is(Trait) then sym.flags else sym.flags | Abstract
      sym.copySymDenotation(initFlags = flags, info = prunedInfo(sym))
    else sym
  }

  private def prunedInfo(sym: SymDenotation)(using Context): Type =
    val clsInfo = sym.asClass.classInfo
    clsInfo.derivedClassInfo(decls = clsInfo.decls.filteredScope(!isDeletable(_)))

  override def transformTemplate(tree: Template)(using Context): Tree = 
    if !ctx.compilationUnit.hasSpecializations then tree 
    else
      val inSkeleton = isMemberClassOfInlineTrait(ctx.owner.enclosingClass)
      cpy.Template(tree)(body = tree.body.flatMap({
        case stmt: ValDef if isEraseable(stmt.symbol) => Some(cpy.ValDef(stmt)(rhs = EmptyTree))
        case stmt: DefDef if isEraseable(stmt.symbol) => Some(cpy.DefDef(stmt)(rhs = EmptyTree))
        case stmt: (ValDef | DefDef) if isDeletable(stmt.symbol) => None
        case stmt: MemberDef => Some(stmt)
        case stmt if inSkeleton => None // initialization code of a skeleton is run by its copies
        case stmt => Some(stmt)
      }))

  /** Is `sym` a class or trait defined (directly or indirectly) as a member of an inline trait? */
  private def isMemberClassOfInlineTrait(sym: Symbol)(using Context): Boolean =
    sym.isClass && !sym.isInlineTrait && !sym.is(Module) && {
      val owner = sym.owner
      owner.isInlineTrait || isMemberClassOfInlineTrait(owner)
    }

  /** Is `owner` an inline trait or a (nested) member class of one? */
  private def isInlineTraitOrMemberClass(owner: Symbol)(using Context): Boolean =
    owner.isInlineTrait || isMemberClassOfInlineTrait(owner)

  private def isEraseable(sym: SymDenotation)(using Context): Boolean =
    sym.exists
    && !sym.isType
    && isInlineTraitOrMemberClass(sym.owner)
    && !sym.isConstructor
    && !sym.is(Param)
    && !sym.is(ParamAccessor)
    && !sym.is(Local)
    && !sym.isLocalDummy

  private def isDeletable(sym: SymDenotation)(using Context): Boolean = 
    !sym.isType
    && isInlineTraitOrMemberClass(sym.owner)
    && (sym.is(Local) || (sym.is(Inline) && !sym.isRetainedInline)) // isRetainedInline not an issue while we block non-local privates as retainedBody is non local private.
    && !sym.is(Param)
    && !sym.is(ParamAccessor)
}

object PruneInlineTraits {
  import tpd._

  val name: String = "pruneInlineTraits"
  val description: String = "drop rhs definitions in inline traits"
}
