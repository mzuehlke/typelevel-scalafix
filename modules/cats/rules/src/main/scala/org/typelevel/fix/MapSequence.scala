/*
 * Copyright 2022 Typelevel
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.typelevel.fix

import scalafix.v1._
import scala.meta._

class MapSequence extends SemanticRule("TypelevelMapSequence") {

  override def description: String =
    "Checks for .map(f).sequence and .map(f).sequence_ and .map(f).sequenceVoid and suggests replacing them with .traverse(f) or .traverseVoid(f) respectively."

  override def isLinter: Boolean = true

  override def fix(implicit doc: SemanticDocument): Patch = {
    doc.tree.collect {
      case DotSequenceCall(_, DotMap(_), diagnostic) => Patch.lint(diagnostic)
      case SequenceCall(_, DotMap(_), diagnostic)    => Patch.lint(diagnostic)
      case DotSequenceCall(_, Map(_), diagnostic)    => Patch.lint(diagnostic)
      case SequenceCall(_, Map(_), diagnostic)       => Patch.lint(diagnostic)
    }.asPatch
  }

}

object SequenceCall {
  private val SequenceSym  = SymbolMatcher.exact("cats/Traverse#sequence().")
  private val Sequence_Sym = SymbolMatcher.exact("cats/Foldable#sequence_().")
  private val SequenceVoid = SymbolMatcher.exact("cats/Foldable#sequenceVoid().")

  def unapply(term: Term)(implicit doc: SemanticDocument): Option[(Term.Select, Term, Diagnostic)] =
    term match {
      case Term.Apply.Initial(select @ Term.Select(_, method: Term.Name), List(receiver)) =>
        val diagnostic = method.value match {
          case "sequence" if SequenceSym.matches(method)      => Some(MapSequenceDiag(term))
          case "sequence_" if Sequence_Sym.matches(method)    => Some(MapSequence_Diag(term))
          case "sequenceVoid" if SequenceVoid.matches(method) => Some(MapSequenceVoidDiag(term))
          case _                                              => None
        }
        diagnostic.map(d => (select, receiver, d))
      case _ => None
    }
}

object DotSequenceCall {
  private val SequenceSym = SymbolMatcher.exact("cats/Traverse.Ops#sequence().")
  private val Sequence_Sym =
    SymbolMatcher.exact("cats/syntax/NestedFoldableOps#sequence_().")
  private val SequenceVoidSym =
    SymbolMatcher.exact("cats/syntax/NestedFoldableOps#sequenceVoid().")

  def unapply(term: Term)(implicit doc: SemanticDocument): Option[(Term.Select, Term, Diagnostic)] =
    term match {
      case select @ Term.Select(receiver, method: Term.Name) =>
        val diagnostic = method.value match {
          case "sequence" if SequenceSym.matches(method)         => Some(MapSequenceDiag(term))
          case "sequence_" if Sequence_Sym.matches(method)       => Some(MapSequence_Diag(term))
          case "sequenceVoid" if SequenceVoidSym.matches(method) => Some(MapSequenceVoidDiag(term))
          case _                                                 => None
        }
        diagnostic.map(d => (select, receiver, d))
      case _ => None
    }
}

object Map {
  val MapSym = SymbolMatcher.exact("cats/Applicative#map().")

  def unapply(term: Term)(implicit doc: SemanticDocument): Option[Term.Select] = term match {
    case Term.Apply.After_4_6_0(
          Term.Apply.After_4_6_0(
            select @ Term.Select(_, map @ Term.Name("map")),
            _
          ),
          _
        ) if MapSym.matches(map) =>
      Some(select)
    case _ => None
  }
}

object DotMap {
  def unapply(term: Term): Option[Term.Select] = term match {
    case Term.Apply.After_4_6_0(select @ Term.Select(_, Term.Name("map")), _) =>
      Some(select)
    case _ => None
  }
}

final case class MapSequenceDiag(t: Tree) extends Diagnostic {
  override def message: String    = ".map(f).sequence can be replaced by .traverse(f)"
  override def position: Position = t.pos
  override def categoryID: String = "mapSequence"
}

final case class MapSequence_Diag(t: Tree) extends Diagnostic {
  override def message: String    = ".map(f).sequence_ can be replaced by .traverseVoid(f)"
  override def position: Position = t.pos
  override def categoryID: String = "mapSequence_"
}

final case class MapSequenceVoidDiag(t: Tree) extends Diagnostic {
  override def message: String    = ".map(f).sequenceVoid can be replaced by .traverseVoid(f)"
  override def position: Position = t.pos
  override def categoryID: String = "mapSequenceVoid"
}
