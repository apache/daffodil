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

package org.apache.daffodil.io.processors.charset

import java.nio.CharBuffer
import java.nio.LongBuffer

import org.apache.daffodil.io.DataInputStream.NotEnoughDataException
import org.apache.daffodil.io.FormatInfo
import org.apache.daffodil.io.InputSource
import org.apache.daffodil.io.InputSourceDataInputStream
import org.apache.daffodil.lib.exceptions.Assert
import org.apache.daffodil.lib.exceptions.ThinException
import org.apache.daffodil.lib.schema.annotation.props.gen.EncodingErrorPolicy
import org.apache.daffodil.lib.util.MaybeChar

class BitsCharsetDecoderMalformedException(val malformedBits: Int) extends ThinException

class BitsCharsetDecoderUnalignedCharDecodeException(val bitPos1b: Long) extends ThinException {
  def bitAlignment1b = bitPos1b % 8
  def bytePos1b = ((bitPos1b - 1) / 8) + 1

  override def getMessage(): String = {
    s"Charset not byte aligned. bitAlignment1b=${bitAlignment1b}, bitPos1b=${bitPos1b}, bytePos1b=${bytePos1b}."
  }
}

trait BitsCharsetDecoderState

object BitsCharsetDecoder {

  /**
   * A bulk decode of fewer characters than this has not paid for itself.
   */
  val MinWorthwhileRun = 4

  /**
   * The most characters decoded one at a time before bulk decoding is tried again.
   */
  val MaxRunBackoff = 32
}

abstract class BitsCharsetDecoder {

  /**
   * Decode a single character
   *
   * This should read data via the InputSourceDataInputStream in whatever manner is most
   * efficient, as long as at the end of the decode the bitPosition0b is set to
   * to end of the character.
   *
   * If there was a decode error, the bit position should be set to the end of
   * malformed bits and a BitsCharsetDecoderMalformedException should be thrown
   * specifying how many bits were malformed.
   */
  protected def decodeOneChar(dis: InputSourceDataInputStream, finfo: FormatInfo): Char

  /**
   * Decode multiple characters into a CharBuffer, keeping track of the
   * bit positions after each Char decode
   *
   * Decodes at most chars.remaining() characters in the chars CharBuffer. If
   * bitPositions is provided, for each decoded character the bitPosition0b
   * where the character decode operation finished is stored in the
   * bitPositions LongBuffer. Upon return of the decode operation, the
   * bitPosition0b of the InputSourceDataInputStream will be the end of the last
   * successful character decode operation. Returns the number of successfully
   * decode characters.
   */
  final def decode(
    dis: InputSourceDataInputStream,
    finfo: FormatInfo,
    chars: CharBuffer,
    bitPositions: LongBuffer = null
  ): Int = {
    Assert.invariant(bitPositions == null || (chars.remaining <= bitPositions.remaining))

    var keepDecoding = true
    val charsToDecode = chars.remaining
    var numDecoded = 0

    // A bulk decode that gets only a character or two costs more than it saves, as in
    // mostly multibyte text. After one, decode some characters one at a time before
    // trying again, for longer after each one that does not pay off.
    var charsBeforeNextRun = 0
    var runBackoff = 1

    while (keepDecoding && numDecoded < charsToDecode) {
      if (charsBeforeNextRun > 0) {
        charsBeforeNextRun -= 1
      } else {
        // Take whatever the decoder can do cheaply in bulk. Anything it can't,
        // such as a character that needs more care, errors, or data that is not
        // buffered yet, is decoded one at a time below.
        val run = decodeRun(dis, finfo, chars, bitPositions)
        numDecoded += run
        if (run >= BitsCharsetDecoder.MinWorthwhileRun) {
          runBackoff = 1
        } else {
          charsBeforeNextRun = runBackoff
          runBackoff = Math.min(runBackoff * 2, BitsCharsetDecoder.MaxRunBackoff)
        }
      }
      if (numDecoded < charsToDecode) {
        val maybeChar = decodeOneHandleMalformed(dis, finfo)
        if (maybeChar.isDefined) {
          chars.put(maybeChar.get)
          if (bitPositions != null) {
            bitPositions.put(dis.bitPos0b)
          }
          numDecoded += 1
        } else {
          keepDecoding = false
        }
      }
    }
    numDecoded
  }

  /**
   * Optionally decodes a run of characters cheaper than one at a time, giving
   * exactly what it would. Stops at anything it can't handle, waits for data only
   * for the first byte, and returns the count (0 allowed). A decoder that changes
   * how it decodes one character must also override this.
   */
  protected def decodeRun(
    dis: InputSourceDataInputStream,
    finfo: FormatInfo,
    chars: CharBuffer,
    bitPositions: LongBuffer
  ): Int = 0

  /**
   * Attempts to decode a single char, handling error encoding policy
   */
  @inline private def decodeOneHandleMalformed(
    dis: InputSourceDataInputStream,
    finfo: FormatInfo
  ): MaybeChar = {
    try {
      val c = decodeOneChar(dis, finfo)
      MaybeChar(c)
    } catch {
      case e: BitsCharsetDecoderMalformedException => {
        if (e.malformedBits == 0) {
          // ran out of data, return nothing and end the decode
          MaybeChar.Nope
        } else {
          finfo.encodingErrorPolicy match {
            case EncodingErrorPolicy.Replace => {
              MaybeChar(0xfffd.toChar)
            }
            case EncodingErrorPolicy.Error => {
              // back up to before the malformed data occurred
              // dis.setBitPosition(dis.bitPos0b - e.malformedBits)
              // MaybeChar.Nope // TODO: should this rethrow the exception instead? So callers of decode must determine how to handle decode errors
              Assert.impossible("dfdl:encodingErrorPolicy=\"error\" is not yet implemented")
            }
          }
        }
      }
    }
  }

  def reset(): Unit

  /**
   * True if the decoder has already decoded a character that it has not yet
   * returned, such as the second half of a surrogate pair, so that the next
   * character it returns is not read from the data. The decoder must be reset,
   * or that character returned, before decoding from some other place.
   */
  def hasUnreturnedChar: Boolean = false

  /**
   * True if, once reset, what it gives for a character depends only on the bytes
   * and the format info, never on what it decoded before. Only then may decoded
   * characters be kept and read again after the stream is moved back. The default,
   * false, is the safe answer for a decoder that keeps state of its own.
   */
  def isRepeatable: Boolean = false

  /**
   * True if decoding depends on nothing in the format info but the error policy
   * and alignment: not byte order, bit order or utf16Width, which may be
   * expressions not yet evaluable where text is scanned. The default, false, is
   * the safe answer for a decoder not known to be.
   */
  def ignoresByteOrderAndBitOrder: Boolean = false
}

/**
 * Base class for byte based decoders
 *
 * Provides methods to get a single byte. Also
 * handles logic related to error encoding policy and the replacement
 * characters. Implementing class only need to use the provided methods to get
 * a byte(s) and convert to a char and perform validation on the code point.
 */
abstract class BitsCharsetDecoderByteSize extends BitsCharsetDecoder {

  // gets the next byte from the data, returns an int in the range 0 to 255
  @inline protected final def getByte(
    dis: InputSourceDataInputStream,
    bitsConsumedSoFar: Int
  ): Int = {
    if (!dis.isDefinedForLength(8)) {
      throw new BitsCharsetDecoderMalformedException(bitsConsumedSoFar)
    }
    if (!dis.isAligned(8)) {
      throw new BitsCharsetDecoderUnalignedCharDecodeException(dis.bitPos1b)
    }
    // read directly from the input source. This should be faster, but makes
    // assumptions that data is aligned. This should always succeed due to
    // the above check
    val byte = dis.inputSource.get()
    // need to update the bitPosition since the inputsource maintains its own
    // position
    dis.setBitPos0b(dis.bitPos0b + 8)
    byte
  }

  override def reset(): Unit = {
    // do nothing
  }

  private val runBytes = new Array[Byte](256)

  /**
   * For encodings where a byte below limitExclusive is a whole character (US-ASCII,
   * ASCII-range UTF-8, ISO-8859-1; DFDL spec 11), decodes the leading run of such
   * bytes already buffered, within the bit limit and byte aligned. Errors and
   * anything else are left to decoding one character at a time.
   */
  protected final def decodeByteRun(
    dis: InputSourceDataInputStream,
    chars: CharBuffer,
    bitPositions: LongBuffer,
    limitExclusive: Int
  ): Int = {
    if (!dis.isAligned(8)) {
      0 // decoding one character reports this
    } else {
      val startBitPos0b = dis.bitPos0b
      val maxBytes = Math.min(chars.remaining.toLong, bytesWithinBitLimit(dis, startBitPos0b))
      val read =
        if (maxBytes < 1) {
          0
        } else {
          readRunBytes(dis.inputSource, startBitPos0b / 8, maxBytes, limitExclusive)
        }
      if (read == 0) {
        0
      } else {
        val used = putRunChars(read, chars, bitPositions, startBitPos0b, limitExclusive)
        // we read `read` bytes, so go back to the end of the last one we used
        dis.setBitPos0b(startBitPos0b + (used.toLong * 8))
        used
      }
    }
  }

  /** How many whole bytes can be read from the bit position before the bit limit, if any. */
  private def bytesWithinBitLimit(dis: InputSourceDataInputStream, bitPos0b: Long): Long = {
    val bitLimit0b = dis.bitLimit0b
    if (bitLimit0b.isDefined) {
      (bitLimit0b.get - bitPos0b) / 8
    } else {
      Long.MaxValue
    }
  }

  /**
   * Reads the first byte of the run, waiting for it if needed, since decoding needs it
   * anyway, then only as many more as are already buffered, up to the maximum. Returns
   * how many were read. If the first byte is not below the limit, it returns 0 and leaves
   * the source where it started.
   */
  private def readRunBytes(
    source: InputSource,
    startBytePos0b: Long,
    maxBytes: Long,
    limitExclusive: Int
  ): Int = {
    val first = source.get()
    if (first < 0) {
      0
    } else if (first >= limitExclusive) {
      source.position(startBytePos0b)
      0
    } else {
      runBytes(0) = first.toByte
      val more = Math
        .min(
          Math.min(maxBytes - 1L, runBytes.length - 1L),
          source.knownBytesAvailable()
        )
        .toInt
      if (more > 0 && source.get(runBytes, 1, more)) {
        1 + more
      } else {
        1
      }
    }
  }

  /**
   * Decodes the bytes at the start of the run that are below the limit, stopping at the
   * first one that is not. Each character goes into the output, and the bit position
   * where it ends is recorded too when positions are wanted. Returns how many were decoded.
   */
  private def putRunChars(
    read: Int,
    chars: CharBuffer,
    bitPositions: LongBuffer,
    startBitPos0b: Long,
    limitExclusive: Int
  ): Int = {
    var i = 0
    while (i < read && (runBytes(i) & 0xff) < limitExclusive) {
      chars.put((runBytes(i) & 0xff).toChar)
      if (bitPositions != null) {
        bitPositions.put(startBitPos0b + ((i + 1).toLong * 8))
      }
      i += 1
    }
    i
  }
}

/**
 * Some encodings need state, but only for the storing of a low surrogate
 * pair. This encapsulates that logic. When a class extends this class, it ust
 * implement deocodeOneUnicodeChar, which should decode one char, and if there
 * is a high/low surrogate pair it should call setLowSurrgoate on the low and
 * return the high.
 */
abstract class BitsCharsetDecoderCreatesSurrogates extends BitsCharsetDecoderByteSize {

  class BitsCharsetDecoderSurrogateState(
    var lowSurrogate: MaybeChar = MaybeChar.Nope
  ) extends BitsCharsetDecoderState

  protected var state = new BitsCharsetDecoderSurrogateState()

  final protected override def decodeOneChar(
    dis: InputSourceDataInputStream,
    finfo: FormatInfo
  ): Char = {
    if (state.lowSurrogate.isDefined) {
      val low = state.lowSurrogate.get
      state.lowSurrogate = MaybeChar.Nope
      low
    } else {
      decodeOneUnicodeChar(dis, finfo)
    }
  }

  protected def decodeOneUnicodeChar(dis: InputSourceDataInputStream, finfo: FormatInfo): Char

  protected def setLowSurrogate(low: Char): Unit = state.lowSurrogate = MaybeChar(low)

  override def hasUnreturnedChar: Boolean = state.lowSurrogate.isDefined

  override def reset(): Unit = state.lowSurrogate = MaybeChar.Nope
}

final class BitsCharsetNonByteSizeDecoder(charset: BitsCharsetNonByteSize)
  extends BitsCharsetDecoder {

  protected def decodeOneChar(dis: InputSourceDataInputStream, finfo: FormatInfo): Char = {
    val code =
      try {
        dis.getUnsignedLong(charset.bitWidthOfACodeUnit, finfo).toInt
      } catch {
        case e: NotEnoughDataException => throw new BitsCharsetDecoderMalformedException(0)
      }
    charset.codeToChar(code)
  }

  // Text has no byte order (DFDL spec 11.3), and the charset fixes the bit order, which
  // the schema must agree with.
  override def ignoresByteOrderAndBitOrder: Boolean = true

  override def isRepeatable: Boolean = true

  override def reset(): Unit = {
    // do nothing
  }
}
