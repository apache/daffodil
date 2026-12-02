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
package org.apache.daffodil.io

import java.nio.CharBuffer
import java.nio.LongBuffer

import org.apache.daffodil.io.processors.charset.BitsCharsetDecoder
import org.apache.daffodil.lib.exceptions.ThinException
import org.apache.daffodil.lib.schema.annotation.props.gen.BitOrder
import org.apache.daffodil.lib.schema.annotation.props.gen.ByteOrder
import org.apache.daffodil.lib.schema.annotation.props.gen.EncodingErrorPolicy
import org.apache.daffodil.lib.schema.annotation.props.gen.UTF16Width
import org.apache.daffodil.lib.util.Maybe
import org.apache.daffodil.lib.util.MaybeULong

/** A scan needs to see more characters ahead than the window may hold. */
class CharWindowLimitExceeded(val limit: Int) extends ThinException {
  override def getMessage(): String =
    s"A delimiter or escape needs to look ahead more than $limit characters."
}

object DecodedCharWindow {

  /** Max characters kept ahead of the read position. */
  val WindowSize = 64

  /** Characters a fill decodes ahead however much is buffered, as it always has. */
  val MinFetchSize = 8

  /** Max bytes a decoder takes for a character. UTF-8 takes up to 6 for a malformed one. */
  val MaxBytesPerChar = 8

  /** Max characters the window grows to, so a long run of white space in a delimiter can't use all memory. */
  val MaxWindowSize = 1 << 20
}

/**
 * Window of decoded characters, with the bit position at the end of each.
 *
 * It is kept across resets and backtracking, so a scan does not decode the same
 * characters again. It is reused only if its decoder says that it repeats, it was
 * decoded under the same settings, the new position is a character boundary in it,
 * and it holds no surrogate. It never ends between the halves of a surrogate pair.
 */
final class DecodedCharWindow {
  import DecodedCharWindow.*

  // How many characters are kept ahead, which grows when a scan looks further ahead.
  private var windowSize = WindowSize

  // Buffers, empty when made, with a spare slot to take the second half of a
  // surrogate pair.
  private var _chars: CharBuffer = null
  private var _endPositions: LongBuffer = null

  private def getChars: CharBuffer = {
    if (_chars eq null) {
      _chars = CharBuffer.allocate(windowSize + 1)
      _chars.limit(0)
    }
    _chars
  }

  private def getEndPositions: LongBuffer = {
    if (_endPositions eq null) {
      _endPositions = LongBuffer.allocate(windowSize + 1)
      _endPositions.limit(0)
    }
    _endPositions
  }

  /** Bit position where the first character in the buffers starts. */
  private var startBitPos0b = 0L

  /** Where the stream's bit position is if nothing outside has moved it since the last read. */
  var expectedBitPos0b = 0L

  /** False once decoding has found no more data after the window. */
  var moreDataAvailable = true

  // Windows with a surrogate are never reused. A decoder keeps the second half of
  // a pair as state that can't be repositioned within a window. The spec does not
  // ask for this, as it has one character above U+FFFF (11.2.2).
  private var hasSurrogate = false

  private val decodingSettings = new DecodingSettings

  // ---- reading

  /** The number of characters from the read position to the end of the window. */
  def available: Int = getChars.remaining

  /** The character i places after the read position. */
  def charAt(i: Int): Char = getChars.get(getChars.position() + i)

  /** The bit position after the character i places after the read position. */
  def endBitPosOf(i: Int): Long = getEndPositions.get(getEndPositions.position() + i)

  /** Moves the read position past n characters. */
  def skip(n: Int): Unit = {
    getChars.position(getChars.position() + n)
    getEndPositions.position(getEndPositions.position() + n)
  }

  /** Appends the n characters from the read position to sb. */
  def appendTo(sb: scala.collection.mutable.StringBuilder, n: Int): Unit =
    sb.appendAll(getChars.array(), getChars.arrayOffset() + getChars.position(), n)

  // ---- reuse

  /** Empties the window, and resets the decoder that decoded what is thrown away. */
  def clear(): Unit = {
    // A window that has not been used has no buffers yet, and does not need them to be empty.
    if (_chars ne null) {
      _chars.position(0).limit(0)
    }
    if (_endPositions ne null) {
      _endPositions.position(0).limit(0)
    }
    moreDataAvailable = true
    expectedBitPos0b = 0L
    hasSurrogate = false
    decodingSettings.discard()
    if (windowSize > WindowSize) {
      windowSize = WindowSize
      _chars = null
      _endPositions = null
    }
  }

  /** True if the window is what decoding would give under these settings. */
  def canReuseFor(finfo: FormatInfo, bitLimit0b: MaybeULong): Boolean =
    !hasSurrogate && decodingSettings.matches(finfo, bitLimit0b)

  /**
   * Moves the read position to the character boundary at bitPos0b, if there is
   * one in the window, and returns true. Otherwise leaves the window as it was.
   */
  def seekTo(bitPos0b: Long): Boolean = {
    val limit = getEndPositions.limit()
    if (limit == 0 || hasSurrogate || !decodingSettings.isRepeatable) {
      false
    } else if (bitPos0b == startBitPos0b) {
      getChars.position(0)
      getEndPositions.position(0)
      true
    } else {
      val found = indexOfEnd(bitPos0b, limit)
      if (found >= 0) {
        getChars.position(found + 1)
        getEndPositions.position(found + 1)
      }
      found >= 0
    }
  }

  // The end positions strictly increase, as a character takes at least one bit.
  private def indexOfEnd(bitPos0b: Long, limit: Int): Int = {
    var lo = 0
    var hi = limit - 1
    var found = -1
    while (found < 0 && lo <= hi) {
      val mid = (lo + hi) >>> 1
      val endPos = getEndPositions.get(mid)
      if (endPos == bitPos0b) {
        found = mid
      } else if (endPos < bitPos0b) {
        lo = mid + 1
      } else {
        hi = mid - 1
      }
    }
    found
  }

  // ---- filling

  /**
   * Decodes more characters after those in the window, keeping those not yet
   * read. The stream's bit position is left wherever decoding put it.
   */
  def fill(dis: InputSourceDataInputStream, finfo: FormatInfo): Unit = {
    if (_chars != null && getChars.remaining() >= windowSize) {
      grow(dis)
    }
    val wasEmpty = getEndPositions.limit() == 0
    if (wasEmpty) {
      decodingSettings.set(finfo, dis.bitLimit0b)
    }
    val newStartBitPos0b = startOfFirstUnreadChar(dis, wasEmpty)
    if (!wasEmpty) {
      dis.setBitPos0b(getEndPositions.get(getEndPositions.limit() - 1))
    }
    // Moving what is unread to the start copies all of it onto itself when nothing has
    // been read, and a long match would do that again for each refill.
    if (getChars.position() == 0) {
      getChars.position(getChars.limit()).limit(getChars.capacity())
      getEndPositions.position(getEndPositions.limit()).limit(getEndPositions.capacity())
    } else {
      getChars.compact()
      getEndPositions.compact()
    }
    startBitPos0b = newStartBitPos0b
    limitDecodeAhead(dis)
    var numDecoded = 0
    try {
      numDecoded = finfo.decoder.decode(dis, finfo, getChars, getEndPositions)
      numDecoded += finishSurrogatePair(dis, finfo)
    } catch {
      case t: Throwable => {
        // The buffers are mid-write, and would be read as characters the next scan.
        clear()
        throw t
      }
    }
    getChars.flip()
    getEndPositions.flip()
    var i = getChars.limit() - numDecoded
    while (!hasSurrogate && i < getChars.limit()) {
      hasSurrogate = Character.isSurrogate(getChars.get(i))
      i += 1
    }
    if (numDecoded == 0) {
      moreDataAvailable = false
    }
  }

  // A scan that has to see more than the window holds, such as a run of white space
  // in a delimiter, makes it twice as big, keeping the characters not yet read.
  private def grow(dis: InputSourceDataInputStream): Unit = {
    if (windowSize >= MaxWindowSize) {
      throw new CharWindowLimitExceeded(MaxWindowSize)
    }
    val firstUnread = startOfFirstUnreadChar(dis, false)
    val biggerChars = CharBuffer.allocate(2 * windowSize + 1)
    biggerChars.put(getChars).flip()
    val biggerEnds = LongBuffer.allocate(2 * windowSize + 1)
    biggerEnds.put(getEndPositions).flip()
    _chars = biggerChars
    _endPositions = biggerEnds
    startBitPos0b = firstUnread
    windowSize *= 2
  }

  // Worked out before the characters already read are thrown away.
  private def startOfFirstUnreadChar(dis: InputSourceDataInputStream, wasEmpty: Boolean): Long =
    if (wasEmpty) {
      dis.bitPos0b // after any alignment
    } else if (getEndPositions.position() > 0) {
      getEndPositions.get(getEndPositions.position() - 1)
    } else {
      startBitPos0b
    }

  // Decoding ahead can block on a socket whose sender is waiting on us. So decode
  // a few characters ahead as always, and beyond that only as many as the bytes
  // already buffered can supply, at up to the max bytes a character can take.
  private def limitDecodeAhead(dis: InputSourceDataInputStream): Unit = {
    val kept = getChars.position()
    val bufferedChars = dis.inputSource.knownBytesAvailable() / MaxBytesPerChar
    val toDecode = Math
      .min(
        (windowSize - kept).toLong,
        Math.max(1L, Math.max((MinFetchSize - kept).toLong, bufferedChars)) // always one more
      )
      .toInt
    getChars.limit(kept + toDecode)
    getEndPositions.limit(kept + toDecode)
  }

  // A window must not end between the halves of a surrogate pair, or the decoder
  // would hold the second half and hand it to whatever decodes next. The spare
  // slot takes it, and decoding it reads nothing. Returns how many were decoded.
  private def finishSurrogatePair(dis: InputSourceDataInputStream, finfo: FormatInfo): Int =
    if (finfo.decoder.hasUnreturnedChar) {
      getChars.limit(getChars.position() + 1)
      getEndPositions.limit(getEndPositions.position() + 1)
      finfo.decoder.decode(dis, finfo, getChars, getEndPositions)
    } else {
      0
    }

  /**
   * What the window was decoded under, which it can only be reused under again:
   * the decoder, error policy (DFDL spec 11.2.1), alignment (12.1.2) and bit limit
   * (12.3.2), and byte order, bit order and utf16Width (11) only for a window that
   * can be reused and a decoder that uses them, as they may not be evaluable where
   * text is scanned.
   */
  private final class DecodingSettings {
    private var decoder: BitsCharsetDecoder = null // null when there is no window
    private var bitOrder: BitOrder = null
    private var byteOrder: ByteOrder = null
    private var utf16Width: Maybe[UTF16Width] = Maybe.Nope
    private var errorPolicy: EncodingErrorPolicy = null
    private var alignmentInBits = 0
    private var bitLimit0b: MaybeULong = MaybeULong.Nope

    def set(finfo: FormatInfo, bitLimit0b: MaybeULong): Unit = {
      decoder = finfo.decoder
      if (decoder.isRepeatable && !decoder.ignoresByteOrderAndBitOrder) {
        bitOrder = finfo.bitOrder
        byteOrder = finfo.byteOrder
        utf16Width = finfo.maybeUTF16Width
      }
      errorPolicy = finfo.encodingErrorPolicy
      alignmentInBits = finfo.encodingMandatoryAlignmentInBits
      this.bitLimit0b = bitLimit0b
    }

    def isRepeatable: Boolean = decoder != null && decoder.isRepeatable

    def matches(finfo: FormatInfo, bitLimit0b: MaybeULong): Boolean =
      isRepeatable &&
        (decoder eq finfo.decoder) &&
        (decoder.ignoresByteOrderAndBitOrder || sameOrdersAndWidth(finfo)) &&
        (errorPolicy eq finfo.encodingErrorPolicy) &&
        alignmentInBits == finfo.encodingMandatoryAlignmentInBits &&
        this.bitLimit0b == bitLimit0b

    private def sameOrdersAndWidth(finfo: FormatInfo): Boolean = {
      val width = finfo.maybeUTF16Width
      (bitOrder eq finfo.bitOrder) &&
      (byteOrder eq finfo.byteOrder) &&
      utf16Width.isDefined == width.isDefined &&
      (!width.isDefined || (utf16Width.get eq width.get))
    }

    /** Forgets what is recorded, and resets the decoder so it keeps nothing from the window. */
    def discard(): Unit = {
      if (decoder != null) {
        decoder.reset()
      }
      decoder = null
    }
  }
}
