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

package org.apache.daffodil.runtime1.dsom

import java.math.BigDecimal as JBigDecimal
import java.math.BigInteger as JBigInt
import scala.util.matching.Regex

import org.apache.daffodil.lib.exceptions.ThrowsSDE
import org.apache.daffodil.lib.util.Numbers
import org.apache.daffodil.lib.xml.XMLUtils
import org.apache.daffodil.runtime1.dpath.InvalidPrimitiveDataException
import org.apache.daffodil.runtime1.dpath.NodeInfo.PrimType

/**
 * Base sealed trait for compiled XSD facet constraints.
 *
 * Each subclass represents a specific XSD facet, carrying both the original
 * XML string value and, where applicable, a converted representation used for
 * runtime validation.
 *
 * These are used as runtime objects and so must be serializable.
 */
sealed trait Facet extends Serializable {
  def xmlValue: String

  /** Schema component used to report SDEs for this facet. */
  def context: ThrowsSDE

  /** The XSD name of this facet, e.g. "minLength". */
  def facetName: String

  /** The primitive type that [[xmlValue]] is parsed as. */
  def primType: PrimType

  /**
   * Returns true if this local facet does not correctly narrow the remote base
   * facet. The remote facet is always the same kind of facet as this one.
   *
   * The default implementation is false for facets where narrowing does not
   * apply (for example, pattern and enumeration).
   */
  protected def isInvalidNarrowing(remote: Facet): Boolean = false

  /**
   * Human readable description of what [[isInvalidNarrowing]] checks, used in
   * diagnostics, e.g. "less than".
   */
  protected def invalidNarrowingRelation: String = ""

  /**
   * Validates this local facet against the remote base facet.
   * Throws SDE if this facet does not correctly narrow the base.
   * Returns this facet if valid.
   */
  final def narrow(remote: Facet): Facet = {
    if (isInvalidNarrowing(remote))
      context.SDE(
        "Invalid %s facet restriction: local value (%s) is %s the base value (%s)",
        facetName,
        xmlValue,
        invalidNarrowingRelation,
        remote.xmlValue
      )
    this
  }
}

type ElemFacets = Seq[Facet]

/**
 * Base abstract class for integer facets. Parses [[xmlValue]] to [[JBigInt]]
 * once using [[primType]], which defaults to xs:nonNegativeInteger and so
 * rejects non-integers and negative values. Facets that must also be nonzero
 * (e.g. totalDigits) override [[requirePositive]].
 */
abstract class FacetInteger(val xmlValue: String, val context: ThrowsSDE) extends Facet {

  def primType: PrimType = PrimType.NonNegativeInteger

  /** If true, zero is also rejected. */
  protected def requirePositive: Boolean = false

  val bigIntValue: JBigInt = {
    val localFacet =
      try {
        primType.fromXMLString(xmlValue).getBigInt
      } catch {
        case e: InvalidPrimitiveDataException =>
          context.SDE("invalid %s facet restriction: %s", facetName, e.getMessage)
      }
    if (requirePositive && localFacet.signum() != 1)
      context.SDE("The %s facet must be a positive integer.", facetName)
    localFacet
  }
}

/**
 * Base abstract class for facets whose value is a [[JBigDecimal]] (minInclusive,
 * maxInclusive, minExclusive, maxExclusive). Parses [[xmlValue]] using
 * [[primType]] during construction, which also validates that the value is in
 * the range of that type. Dates and times are converted to a [[JBigDecimal]].
 */
abstract class FacetDecimal(
  val xmlValue: String,
  val primType: PrimType,
  val context: ThrowsSDE
) extends Facet {

  val bigDecimalValue: JBigDecimal = {
    try {
      primType match {
        case PrimType.DateTime | PrimType.Date | PrimType.Time =>
          try {
            primType.fromXMLString(xmlValue).getCalendar.toJBigDecimal
          } catch {
            case e: InvalidPrimitiveDataException =>
              context.SDE(
                "Failed to parse %s facet value (%s) to %s.",
                facetName,
                xmlValue,
                primType.toString()
              )
          }
        case _: PrimType.PrimNumeric =>
          try {
            Numbers.asBigDecimal(primType.fromXMLString(xmlValue).getAnyRef)
          } catch {
            case e: InvalidPrimitiveDataException =>
              context.SDE("invalid %s facet restriction: %s", facetName, e.getMessage)
          }
        case _ => new JBigDecimal(xmlValue)
      }
    } catch {
      case e: IllegalArgumentException =>
        context.SDE("invalid %s facet restriction: %s", facetName, e.getMessage)
    }
  }
}

/**
 * Facet for xs:totalDigits. Narrowing requires local <= base.
 * Inlines positive integer validation — value must be strictly
 * greater than zero.
 */
final class FacetTotalDigits(xmlValue: String, context: ThrowsSDE)
  extends FacetInteger(xmlValue, context) {
  def facetName = "totalDigits"
  override protected def requirePositive = true
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigIntValue.compareTo(remote.asInstanceOf[FacetInteger].bigIntValue) > 0
  override protected def invalidNarrowingRelation = "greater than"
}

/** Facet for xs:enumeration. */
final class FacetEnumeration(val xmlValue: String, val context: ThrowsSDE) extends Facet {
  def facetName = "enumeration"
  def primType: PrimType = PrimType.String
}

/**
 * Facet for xs:pattern.
 *
 * The DFDL Infoset can contain strings which hold characters
 * that are not allowed in XML at all.
 *
 * In order to talk about these characters in a XSD pattern facet
 * we use a remapping of such characters into the Unicode
 * Private Use Area, so as to have XML-legal characters.
 *
 * See the section titled "XML Illegal Characters" on this web page:
 * https://daffodil.apache.org/infoset/
 *
 * Before processing a regex of these characters in Daffodil's pattern facet
 * validation, we must remap these PUA characters back to the originally
 * intended code points, since that's what the Infoset strings will contain.
 *
 * Consider the character code 0xB. This is illegal in XML v1.0 documents.
 * A DFDL Schema is an XML Schema, which is an XML document; hence, we cannot
 * use the character with code 0xB directly, nor can we use an XML numeric
 * character entity like &#xB; for it. The character is simply disallowed in
 * XML, including DFDL schemas. Hence, we mention 0xB by using a remapping of it
 * to the PUA area character 0xE00B, which we express by &#xE00B;
 * Hence a pattern regex like "[&#xE00B;&#x20;0-9a-zA-Z]" will match
 * the character with char code 0xB (remapped from E00B), as well as spaces,
 * and alphanumeric characters.
 *
 * The XSD numeric character entity &#xE000; can be used to match ASCII NUL
 * (char code 0).
 *
 * This remapping is for pattern facets, which are inside a DFDL schema,
 * and so will not contain CR characters, since XML reading will convert those
 * to LF. To discuss CR in this pattern we can't use `&#x0d;` syntax because that
 * turns into a CR which gets turned into a LF. Plus the pattern value is
 * an XML attribute, the value of which gets its whitespace collapsed, all
 * line-ending chars converted to spaces, and adjacent spaces collapsed to one.
 *
 * So a pattern facet must use `\r` and '\n' to describe line-endings within the pattern.
 * And in general one must be careful about whitespace.
 */
final class FacetPattern(val xmlValue: String, val context: ThrowsSDE) extends Facet {
  def facetName = "pattern"
  def primType: PrimType = PrimType.String
  lazy val regex: Regex = XMLUtils.remapPUAToXMLIllegalCharacters(xmlValue).r
}

/** Facet for xs:length. Narrowing requires local == base exactly. */
final class FacetLength(xmlValue: String, context: ThrowsSDE)
  extends FacetInteger(xmlValue, context) {
  def facetName = "length"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigIntValue.compareTo(remote.asInstanceOf[FacetInteger].bigIntValue) != 0
  override protected def invalidNarrowingRelation = "not equal to"
}

/** Facet for xs:minLength. Narrowing requires local >= base. */
final class FacetMinLength(xmlValue: String, context: ThrowsSDE)
  extends FacetInteger(xmlValue, context) {
  def facetName = "minLength"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigIntValue.compareTo(remote.asInstanceOf[FacetInteger].bigIntValue) < 0
  override protected def invalidNarrowingRelation = "less than"
}

/** Facet for xs:maxLength. Narrowing requires local <= base. */
final class FacetMaxLength(xmlValue: String, context: ThrowsSDE)
  extends FacetInteger(xmlValue, context) {
  def facetName = "maxLength"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigIntValue.compareTo(remote.asInstanceOf[FacetInteger].bigIntValue) > 0
  override protected def invalidNarrowingRelation = "greater than"
}

/** Facet for xs:fractionDigits. Narrowing requires local <= base. */
final class FacetFractionDigits(xmlValue: String, context: ThrowsSDE)
  extends FacetInteger(xmlValue, context) {
  def facetName = "fractionDigits"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigIntValue.compareTo(remote.asInstanceOf[FacetInteger].bigIntValue) > 0
  override protected def invalidNarrowingRelation = "greater than"
}

/** Facet for xs:minInclusive. Narrowing requires local >= base. */
final class FacetMinInclusive(xmlValue: String, primType: PrimType, context: ThrowsSDE)
  extends FacetDecimal(xmlValue, primType, context) {
  def facetName = "minInclusive"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigDecimalValue.compareTo(remote.asInstanceOf[FacetDecimal].bigDecimalValue) < 0
  override protected def invalidNarrowingRelation = "less than"
}

/** Facet for xs:maxInclusive. Narrowing requires local <= base. */
final class FacetMaxInclusive(xmlValue: String, primType: PrimType, context: ThrowsSDE)
  extends FacetDecimal(xmlValue, primType, context) {
  def facetName = "maxInclusive"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigDecimalValue.compareTo(remote.asInstanceOf[FacetDecimal].bigDecimalValue) > 0
  override protected def invalidNarrowingRelation = "greater than"
}

/** Facet for xs:minExclusive. Narrowing requires local >= base. */
final class FacetMinExclusive(xmlValue: String, primType: PrimType, context: ThrowsSDE)
  extends FacetDecimal(xmlValue, primType, context) {
  def facetName = "minExclusive"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigDecimalValue.compareTo(remote.asInstanceOf[FacetDecimal].bigDecimalValue) < 0
  override protected def invalidNarrowingRelation = "less than"
}

/** Facet for xs:maxExclusive. Narrowing requires local <= base. */
final class FacetMaxExclusive(xmlValue: String, primType: PrimType, context: ThrowsSDE)
  extends FacetDecimal(xmlValue, primType, context) {
  def facetName = "maxExclusive"
  override protected def isInvalidNarrowing(remote: Facet): Boolean =
    bigDecimalValue.compareTo(remote.asInstanceOf[FacetDecimal].bigDecimalValue) > 0
  override protected def invalidNarrowingRelation = "greater than"
}
