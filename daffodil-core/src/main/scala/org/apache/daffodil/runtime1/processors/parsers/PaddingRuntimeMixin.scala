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

import org.apache.daffodil.lib.exceptions.Assert
import org.apache.daffodil.lib.util.MaybeChar
import org.apache.daffodil.runtime1.processors.TextJustificationType

trait PaddingRuntimeMixin {
  protected def justificationTrim: TextJustificationType.Type
  protected def parsingPadChar: MaybeChar

  /**
   * The index of the first character of cs that is left after removing the
   * padding in front of it, if there is some to remove.
   */
  private def indexAfterLeftPadding(cs: CharSequence): Int = justificationTrim match {
    case TextJustificationType.Right | TextJustificationType.Center =>
      // must have a pad character if we are removing padding
      Assert.invariant(parsingPadChar.isDefined)
      val padChar = parsingPadChar.get
      var index = 0
      while (index < cs.length && cs.charAt(index) == padChar) {
        index += 1
      }
      index
    case TextJustificationType.Left | TextJustificationType.None => 0
  }

  /**
   * The index after the last character of cs that is left after removing the
   * padding after it, if there is some to remove. This is not before start.
   */
  private def indexAfterRightPadding(cs: CharSequence, start: Int): Int =
    justificationTrim match {
      case TextJustificationType.Left | TextJustificationType.Center =>
        Assert.invariant(parsingPadChar.isDefined)
        val padChar = parsingPadChar.get
        var end = cs.length
        while (end > start && cs.charAt(end - 1) == padChar) {
          end -= 1
        }
        end
      case TextJustificationType.Right | TextJustificationType.None => cs.length
    }

  /**
   * Removes the padding that the justification calls for. A field that is still
   * in a StringBuilder is copied into a String once, rather than once for the
   * String and again for the substring that removes the padding, and a String
   * is not copied at all unless there is padding to remove.
   */
  def trimByJustification(cs: CharSequence): String = {
    val start = indexAfterLeftPadding(cs)
    val end = indexAfterRightPadding(cs, start)
    if (start == 0 && end == cs.length) {
      cs.toString
    } else {
      cs.subSequence(start, end).toString
    }
  }
}
