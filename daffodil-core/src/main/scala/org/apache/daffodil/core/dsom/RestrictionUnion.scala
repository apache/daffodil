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

package org.apache.daffodil.core.dsom

import scala.collection.mutable.Queue
import scala.xml.Node

import org.apache.daffodil.lib.exceptions.Assert
import org.apache.daffodil.lib.xml.QName
import org.apache.daffodil.lib.xml.RefQName
import org.apache.daffodil.runtime1.dpath.NodeInfo
import org.apache.daffodil.runtime1.dpath.NodeInfo.PrimType
import org.apache.daffodil.runtime1.dsom.*

object Restriction {
  def apply(xmlArg: Node, simpleTypeDef: SimpleTypeDefBase) = {
    val r = new Restriction(xmlArg, simpleTypeDef)
    r.initialize()
    r
  }
}

/**
 * A schema component for simple type restrictions
 */

final class Restriction private (xmlArg: Node, val simpleTypeDef: SimpleTypeDefBase)
  extends SchemaComponentImpl(xmlArg, simpleTypeDef)
  with Facets
  with NestingLexicalMixin {

  protected[dsom] override def initialize() = {
    super.initialize()
    optUnion
  }

  Assert.invariant(xmlArg.asInstanceOf[scala.xml.Elem].label == "restriction")

  lazy val primType: PrimType = {
    optDirectPrimType.getOrElse(optBaseTypeDef.get.primType)
  }

  /**
   * Defined if the restriction is derived from a union
   */
  lazy val optUnion: Option[Union] = {
    optBaseTypeDef
      .flatMap { _.optUnion }
      .orElse(optBaseTypeDef.flatMap { _.optRestriction.flatMap { _.optUnion } })
  }

  lazy val derivationBaseRestrictions: Seq[Restriction] = {
    val obt = optBaseTypeDef.toSeq
    val res = obt.flatMap { bt =>
      val res = bt.restrictions
      res
    }
    res
  }

  lazy val baseQNameString: String = {
    val baseQNameNodeSeq = xml \ "@base"
    baseQNameNodeSeq.text
  }

  lazy val baseQName: RefQName = {
    val tryBaseQName =
      QName.resolveRef(
        baseQNameString,
        xml.scope,
        noPrefixNamespace,
        tunable.unqualifiedPathStepPolicy
      )
    schemaDefinitionUnless(
      tryBaseQName.isSuccess,
      "Failed to resolve base property reference for xs:restriction: " + tryBaseQName.failed.get.getMessage
    )
    tryBaseQName.get
  }

  /**
   * Exclusive - restriction either has a baseType or a direct primType.
   */
  lazy val (optDirectPrimType, optBaseTypeDef: Option[GlobalSimpleTypeDef]) = {
    val optPT = PrimType.fromQName(baseQName)
    val res =
      if (optPT.isDefined)
        (optPT, None)
      else {
        val optFactory = schemaSet.getGlobalSimpleTypeDef(baseQName)
        val bType =
          optFactory.getOrElse(schemaDefinitionError("No type found for base: " + baseQName))
        (None, Some(bType))
      }
    res
  }

  lazy val localBaseFacets: ElemFacets = {
    // val not var - it's a mutable collection
    val myFacets: Queue[Facet] = Queue.empty[Facet]

    if (localPatternValue.nonEmpty)
      myFacets.enqueue(new FacetPattern(localPatternValue, this))
    if (localLengthValue.nonEmpty)
      myFacets.enqueue(new FacetLength(localLengthValue, this))
    if (localMinLengthValue.nonEmpty)
      myFacets.enqueue(new FacetMinLength(localMinLengthValue, this))
    if (localMaxLengthValue.nonEmpty)
      myFacets.enqueue(new FacetMaxLength(localMaxLengthValue, this))
    if (localMinInclusiveValue.nonEmpty) {
      val facet = new FacetMinInclusive(localMinInclusiveValue, primType, this)
      myFacets.enqueue(facet)
    }
    if (localMaxInclusiveValue.nonEmpty) {
      val facet = new FacetMaxInclusive(localMaxInclusiveValue, primType, this)
      myFacets.enqueue(facet)
    }
    if (localMinExclusiveValue.nonEmpty) {
      val facet = new FacetMinExclusive(localMinExclusiveValue, primType, this)
      myFacets.enqueue(facet)
    }
    if (localMaxExclusiveValue.nonEmpty) {
      val facet = new FacetMaxExclusive(localMaxExclusiveValue, primType, this)
      myFacets.enqueue(facet)
    }
    if (localTotalDigitsValue.nonEmpty)
      myFacets.enqueue(new FacetTotalDigits(localTotalDigitsValue, this))
    if (localFractionDigitsValue.nonEmpty)
      myFacets.enqueue(new FacetFractionDigits(localFractionDigitsValue, this))
    if (localEnumerationValue.nonEmpty)
      myFacets.enqueue(new FacetEnumeration(localEnumerationValue, this))

    myFacets.toSeq
  }

  final lazy val combinedBaseFacets: ElemFacets = {
    val combined: Queue[Facet] = Queue.empty

    if (hasEnumeration) {
      val lValue = localBaseFacets.collectFirst { case f: FacetEnumeration => f }
      val rValue = remoteBaseFacets.collectFirst { case f: FacetEnumeration => f }
      // validate subset if both exist
      for (l <- lValue; r <- rValue) {
        l.xmlValue.foreach(e => {
          if (r.xmlValue.nonEmpty && !r.xmlValue.contains(e))
            SDE("Local enumerations must be a subset of base enumerations.")
        })
      }
      // local wins if present, otherwise remote
      // hasEnumeration guarantees at least one is defined
      combined.enqueue(lValue.orElse(rValue).getOrElse(Assert.impossibleCase))
    }
    // Patterns within a type are OR'd, collect all
    // per http://www.xfront.com/XML-Schema-library/papers/Algorithm-for-Merging-a-simpleType-Dependency-Chain.pdf
    if (hasPattern) {
      val lPattern = localBaseFacets.collect { case f: FacetPattern => f }
      val rPattern = remoteBaseFacets.collect { case f: FacetPattern => f }
      (lPattern ++: rPattern).foreach(combined.enqueue)
    }
    if (hasLength) {
      val facets =
        localBaseFacets.collect { case f: FacetLength => f } ++
          remoteBaseFacets.collect { case f: FacetLength => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasMinLength) {
      val facets =
        localBaseFacets.collect { case f: FacetMinLength => f } ++
          remoteBaseFacets.collect { case f: FacetMinLength => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasMaxLength) {
      val facets =
        localBaseFacets.collect { case f: FacetMaxLength => f } ++
          remoteBaseFacets.collect { case f: FacetMaxLength => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasMinInclusive) {
      val facets =
        localBaseFacets.collect { case f: FacetMinInclusive => f } ++
          remoteBaseFacets.collect { case f: FacetMinInclusive => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasMaxInclusive) {
      val facets =
        localBaseFacets.collect { case f: FacetMaxInclusive => f } ++
          remoteBaseFacets.collect { case f: FacetMaxInclusive => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasMinExclusive) {
      val facets =
        localBaseFacets.collect { case f: FacetMinExclusive => f } ++
          remoteBaseFacets.collect { case f: FacetMinExclusive => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasMaxExclusive) {
      val facets =
        localBaseFacets.collect { case f: FacetMaxExclusive => f } ++
          remoteBaseFacets.collect { case f: FacetMaxExclusive => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasTotalDigits) {
      val facets =
        localBaseFacets.collect { case f: FacetTotalDigits => f } ++
          remoteBaseFacets.collect { case f: FacetTotalDigits => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }
    if (hasFractionDigits) {
      val facets =
        localBaseFacets.collect { case f: FacetFractionDigits => f } ++
          remoteBaseFacets.collect { case f: FacetFractionDigits => f }
      val narrowed = facets.reduce[Facet]((l, r) => l.narrow(r))
      combined.enqueue(narrowed)
    }

    combined.toSeq
  }

  final lazy val remoteBaseFacets = LV(Symbol("remoteBaseFacets")) {
    optBaseTypeDef match {
      case Some(gstd) => gstd.optRestriction.toSeq.flatMap { _.combinedBaseFacets }
      case None => Nil
    }
  }.value

  lazy val enumerations: Seq[EnumerationDef] = {
    val localEnums = (xml \ "enumeration").map(new EnumerationDef(_, simpleTypeDef))
    val enums =
      if (localEnums.isEmpty) {
        val remoteEnums = optBaseTypeDef
          .flatMap(_.optRestriction)
          .map(_.enumerations)
          .getOrElse(Nil)
        remoteEnums
      } else {
        localEnums
      }
    enums
  }

}

object Union {
  def apply(xmlArg: Node, simpleTypeDef: SimpleTypeDefBase) = {
    val u = new Union(xmlArg, simpleTypeDef)
    u.initialize()
    u
  }
}

/**
 * A schema component for simple type unions
 */
final class Union private (val xmlArg: Node, simpleTypeDef: SimpleTypeDefBase)
  extends SchemaComponentImpl(xmlArg, simpleTypeDef)
  with NestingLexicalMixin {
  Assert.invariant(xmlArg.asInstanceOf[scala.xml.Elem].label == "union")

  protected[dsom] override def initialize() = {
    super.initialize()
    unionMemberTypes
  }

  lazy val primType: NodeInfo.PrimType = {
    if (unionMemberTypes.length == 1) {
      // degenerate case of union of 1 thing IS ALLOWED by XSD
      unionMemberTypes.head.primType
    } else {
      Assert.invariant(unionMemberTypes.length > 1)
      val firstMember = unionMemberTypes.head
      val fmpt = firstMember.primType
      val nonMatch = unionMemberTypes.tail.filter { _.primType ne fmpt }
      schemaDefinitionWhen(
        nonMatch.length > 0,
        "All types in a simple type union must have the same primitive type." +
          "The first type's primitive type '%s' does not match: %s.",
        fmpt.globalQName.toQNameString,
        nonMatch.map { _.primType.globalQName.toQNameString }.mkString(", ")
      )
      fmpt
    }
  }

  private lazy val immediateTypeXMLs = xml \ "simpleType"
  private lazy val immediateTypes: Seq[SimpleTypeDefBase] = immediateTypeXMLs.map { node =>
    {
      LocalSimpleTypeDef(node, schemaDocument)
    }
  }

  private lazy val namedTypeQNameStrings = {
    val attribString = (xml \ "@memberTypes").text
    val strings =
      if (attribString == "") Nil
      else attribString.split("""\s+""").toList
    strings
  }
  private lazy val namedTypeQNames = namedTypeQNameStrings.map { qns => resolveQName(qns) }
  private lazy val namedTypes: Seq[GlobalSimpleTypeDef] = namedTypeQNames.map { qn =>
    schemaSet.getGlobalSimpleTypeDef(qn).get
  }
  private lazy val directMemberTypes: Seq[SimpleTypeDefBase] = namedTypes ++ immediateTypes

  lazy val unionMemberTypes: Seq[SimpleTypeDefBase] = {
    schemaDefinitionUnless(
      directMemberTypes.length > 0,
      "A simpleType union must have 2 or more member types. Only %d were found.",
      directMemberTypes.length
    )
    directMemberTypes
  }
}
