package dotty.tools.dotc
package transform

import core._
import Flags._
import Contexts._
import Symbols._
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.Trees._

import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.config.Feature.inlineTraitsEnabledSomewhere
import dotty.tools.dotc.core.Types.*
import scala.collection.mutable

class PostSpecializeInlineTraits extends Phase:
  import tpd.*
  override def phaseName: String = PostSpecializeInlineTraits.name
  
  override def description: String = PostSpecializeInlineTraits.description
  
  override def isEnabled(using Context): Boolean = inlineTraitsEnabledSomewhere

  override protected def run(using Context): Unit = 
    val unit = ctx.compilationUnit
    if unit.hasSpecializations then
      val inlinedMembers = ctx.inlineTraitState.inlineOrigins.flatMap {
        case (inlined, origins) =>
          origins.collect {
            case original if !inlined.isType && inlined.name == original.name =>
              (inlined.owner, original) -> inlined
          }
      }.toMap
      
      // Copies of member classes of inline traits, keyed by the original class and the class they were inlined into
      val inlinedClasses: Map[(Symbol, Symbol), Symbol] =
        ctx.inlineTraitState.inlineOrigins.flatMap {
          case (inlined, origins) if inlined.isClass =>
            origins.collect {
              case original if original.isClass && original.name == inlined.name && original.owner.isInlineTrait =>
                (inlined.owner, original) -> inlined
            }
          case _ => Nil
        }.toMap

      // The parents of a copy of a member class contain a reference to the original class, which must stay.
      val copyParents = mutable.Set.empty[Tree]

      /** Replace references to the original of a member class of an inline trait by the copy
       *  in the inline receiver, if the prefix of the reference is an instance of that receiver.
       */
      object redirectInlinedClasses extends TypeMap:
        def apply(tp: Type): Type = tp match
          case tp: TypeRef if tp.symbol.isClass && tp.symbol.owner.isInlineTrait =>
            val prefix1 = this(tp.prefix)
            prefix1.baseClasses.flatMap(owner => inlinedClasses.get((owner, tp.symbol))).headOption match
              case Some(copy) => TypeRef(prefix1, copy)
              case None => derivedSelect(tp, prefix1)
          case _ => mapOver(tp)

      val copies = inlinedClasses.values.toSet

      /** Redirect references to original member classes in the info of `sym` (its parents, if it is a class). */
      def redirectInfo(sym: Symbol)(using Context): Unit =
        if sym.exists && !copies.contains(sym) then
          sym.info match
            case info: ClassInfo =>
              val parents1 = info.declaredParents.mapConserve(redirectInlinedClasses(_))
              if parents1 ne info.declaredParents then sym.info = info.derivedClassInfo(declaredParents = parents1)
            case info =>
              val info1 = redirectInlinedClasses(info)
              if info1 ne info then sym.info = info1

      def adaptInlinedMembers(tree: Tree): Tree =
        new TreeMap {
          override def transform(tree: Tree)(using Context): Tree = tree match
            case tree: MemberDef if inlinedClasses.nonEmpty =>
              redirectInfo(tree.symbol)
              transformMember(tree)
            case _ => transformOther(tree)

          private def transformMember(tree: Tree)(using Context): Tree = tree match
            case tree @ TypeDef(_, tmpl: Template) if copies.contains(tree.symbol) =>
              tmpl.parents.foreach(_.foreachSubTree(copyParents += _))
              super.transform(tree)
            case _ => super.transform(tree)

          private def transformOther(tree: Tree)(using Context): Tree = tree match
            case tree if inlinedClasses.nonEmpty && tree.isType && !copyParents.contains(tree) && (redirectInlinedClasses(tree.tpe) `ne` tree.tpe) =>
              TypeTree(redirectInlinedClasses(tree.tpe)).withSpan(tree.span).withAttachmentsFrom(tree)
            case select: Select if !select.qualifier.isInstanceOf[Super] && !select.symbol.isType =>
              val qualifier = transform(select.qualifier)
              qualifier.tpe.widen.baseClasses
                .flatMap(owner => inlinedMembers.get((owner, select.symbol)))
                .headOption match
                  case Some(sym) =>
                    qualifier.selectWithSig(sym).withSpan(select.span).withAttachmentsFrom(select)
                  case None =>
                    cpy.Select(select)(qualifier, select.name)
            case _ => super.transform(tree)
        }.transform(tree)
        
      if inlinedMembers.nonEmpty || inlinedClasses.nonEmpty then
        unit.tpdTree = adaptInlinedMembers(unit.tpdTree)

object PostSpecializeInlineTraits:
  val name: String = "postSpecializeInlineTraits"
  val description: String = "Fixup code after inline trait specialization"
