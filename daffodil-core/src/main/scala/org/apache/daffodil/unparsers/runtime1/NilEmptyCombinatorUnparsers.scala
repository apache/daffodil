/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.daffodil.unparsers.runtime1

import org.apache.daffodil.lib.exceptions.Assert
import org.apache.daffodil.lib.util.Maybe
import org.apache.daffodil.runtime1.processors.ElementRuntimeData
import org.apache.daffodil.runtime1.processors.SequenceRuntimeData
import org.apache.daffodil.runtime1.processors.unparsers.*

case class SimpleNilOrValueUnparser(
  ctxt: ElementRuntimeData,
  nilUnparser: Unparser,
  valueUnparser: Unparser
) extends CombinatorUnparser(ctxt) {

  override val runtimeDependencies = Array()

  override def childProcessors = Vector(nilUnparser, valueUnparser)

  def unparse(state: UState): Unit = {
    Assert.invariant(Maybe.WithNulls.isDefined(state.currentInfosetNode))
    val inode = state.currentInfosetNode.asSimple
    // If this element has dfdl:outputValueCalc defined then the nilled value
    // is always ignored and only the OVC value is used. Furthermore, if the
    // element does not have xsi:nilled="true" in the infoset, that means
    // _isNilledSet will be false until the OVC is evaluated. Thus, if the OVC
    // suspends, this call to isNilled will throw a InfosetNoDataException
    // because _isNilled has not been set yet. Rather than having to deal with
    // suspending, only check isNilled for non-OVC elements.
    if (!ctxt.dpathElementCompileInfo.isOutputValueCalc && inode.isNilled)
      nilUnparser.unparse1(state)
    else valueUnparser.unparse1(state)
  }
}

case class ComplexNilOrContentUnparser(
  ctxt: ElementRuntimeData,
  nilUnparser: Unparser,
  contentUnparser: Unparser
) extends CombinatorUnparser(ctxt) {

  override val runtimeDependencies = Array()

  override def childProcessors = Vector(nilUnparser, contentUnparser)

  def unparse(state: UState): Unit = {
    Assert.invariant(Maybe.WithNulls.isDefined(state.currentInfosetNode))
    val inode = state.currentInfosetNode.asComplex
    if (inode.isNilled)
      nilUnparser.unparse1(state)
    else
      contentUnparser.unparse1(state)
  }
}

case class EmptyOrValueUnparser(
  ctxt: ElementRuntimeData,
  emptyUnparser: Unparser,
  valueUnparser: Unparser
) extends CombinatorUnparser(ctxt) {

  override val runtimeDependencies = Array()

  override def childProcessors = Vector(emptyUnparser, valueUnparser)

  def unparse(state: UState): Unit = {
    Assert.invariant(Maybe.WithNulls.isDefined(state.currentInfosetNode))
    val isEmpty =
      if (ctxt.isComplexType) {
        // Complex content is empty if the element has no children, so the next
        // event is the end of this element. Resolving a child event needs the
        // TRD of the first member of a sequence on the stack.
        val first = ctxt.optComplexTypeModelGroupRuntimeData.get match {
          case sq: SequenceRuntimeData => sq.groupMembers.headOption
          case _ => None
        }
        first.foreach { state.pushTRD(_) }
        val atEnd = state.inspect && state.inspectAccessor.isEnd
        first.foreach { state.popTRD(_) }
        atEnd
      } else {
        val inode = state.currentInfosetNode.asSimple
        // The value of an element with dfdl:outputValueCalc may not be known yet,
        // so those always use the value representation.
        !ctxt.dpathElementCompileInfo.isOutputValueCalc && inode.hasValue &&
        (inode.dataValue.getAnyRef match {
          case s: String => s.isEmpty
          case a: Array[Byte] => a.isEmpty
          case _ => false
        })
      }
    if (isEmpty) {
      // The empty representation may write nothing at all.
      if (!emptyUnparser.isEmpty) {
        emptyUnparser.unparse1(state)
      }
    } else {
      valueUnparser.unparse1(state)
    }
  }
}
