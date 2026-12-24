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

package org.apache.daffodil.runtime1.processors.parsers

import org.apache.daffodil.runtime1.processors.Success
import org.apache.daffodil.runtime1.processors.TermRuntimeData

abstract class NilOrValueParser(ctxt: TermRuntimeData, nilParser: Parser, valueParser: Parser)
  extends CombinatorParser(ctxt) {

  override def childProcessors = Vector(nilParser, valueParser)
  override val runtimeDependencies = Array()

  def parse(pstate: PState): Unit = {

    // This isn't technically a point of uncertainty. Nothing in the nilParser
    // can discriminate this PoU. We are really just using this as a technique
    // to be able to reset back to this point if the nil parser fails.
    pstate.withPointOfUncertainty("NilOrValueParser", ctxt) { pou =>
      nilParser.parse1(pstate)

      if (pstate.processorStatus eq Success) {
        // Success indicates we found a nil representation. Set the infoset to nil.
        // withPointOfUncertainty will discard the pou
        pstate.infoset.setNilled()
      } else {
        // Faiulre indiciated we did not find a nil representation. Reset back to the pou and
        // try to parse the value. We do not need to change the nilled state in the infoset
        // since it defaults to not nilled
        pstate.resetToPointOfUncertainty(pou)
        valueParser.parse1(pstate)
      }
    }

  }
}

case class SimpleNilOrValueParser(ctxt: TermRuntimeData, nilParser: Parser, valueParser: Parser)
  extends NilOrValueParser(ctxt, nilParser, valueParser)

case class ComplexNilOrContentParser(
  ctxt: TermRuntimeData,
  emptyParser: Parser,
  contentParser: Parser
) extends NilOrValueParser(ctxt, emptyParser, contentParser)

/**
 * Tries the empty representation first, then the value one.
 */
case class EmptyOrValueParser(ctxt: TermRuntimeData, emptyParser: Parser, valueParser: Parser)
  extends CombinatorParser(ctxt) {

  override def childProcessors = Vector(emptyParser, valueParser)
  override val runtimeDependencies = Array()

  def parse(pstate: PState): Unit = {
    pstate.withPointOfUncertainty("EmptyOrValueParser", ctxt) { pou =>
      emptyParser.parse1(pstate)
      if (pstate.processorStatus ne Success) {
        pstate.resetToPointOfUncertainty(pou)
        valueParser.parse1(pstate)
      }
    }
  }
}

/**
 * Parses an empty representation as defined by dfdl:emptyValueDelimiterPolicy.
 * A delimiter is expected only if the policy allows it, the content must be
 * zero length, and a delimiter the policy disallows must not be present.
 * Otherwise it fails so the caller can try the value representation.
 */
case class EmptyRepParser(
  ctxt: TermRuntimeData,
  policy: String,
  initiator: Option[Parser],
  initiatorAllowed: Boolean,
  content: Parser,
  terminator: Option[Parser],
  terminatorAllowed: Boolean
) extends CombinatorParser(ctxt) {

  override def childProcessors = (initiator.toVector :+ content) ++ terminator
  override val runtimeDependencies = Array()

  private def isPresent(pstate: PState, delimiter: Parser): Boolean = {
    var found = false
    pstate.withPointOfUncertainty("EmptyRepDisallowedDelimiter", ctxt) { pou =>
      delimiter.parse1(pstate)
      found = pstate.processorStatus eq Success
      pstate.resetToPointOfUncertainty(pou)
    }
    found
  }

  def parse(pstate: PState): Unit = {
    if (initiatorAllowed) {
      initiator.foreach { _.parse1(pstate) }
      if (pstate.processorStatus ne Success) {
        return
      }
    } else if (initiator.exists { isPresent(pstate, _) }) {
      PE(
        pstate,
        "dfdl:emptyValueDelimiterPolicy='%s' does not allow an initiator on an empty element, but one was found",
        policy
      )
      return
    }
    val startBitPos = pstate.bitPos0b
    content.parse1(pstate)
    if (pstate.processorStatus ne Success) {
      return
    }
    if (pstate.bitPos0b != startBitPos) {
      PE(
        pstate,
        "dfdl:emptyValueDelimiterPolicy='%s' requires empty content, but the content was not empty",
        policy
      )
      return
    }
    if (terminatorAllowed) {
      terminator.foreach { _.parse1(pstate) }
    } else if (terminator.exists { isPresent(pstate, _) }) {
      PE(
        pstate,
        "dfdl:emptyValueDelimiterPolicy='%s' does not allow a terminator on an empty element, but one was found",
        policy
      )
    }
  }
}
