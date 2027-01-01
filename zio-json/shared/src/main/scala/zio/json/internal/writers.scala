/*
 * Copyright 2019-2022 John A. De Goes and the ZIO Contributors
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
package zio.json.internal

// Implementations of java.io.Writer that are faster (2x) because they do not
// synchronize on a lock
// a minimal subset of java.io.Writer that can be optimised
trait Write {
  def write(c: Char): Unit
  def write(s: String): Unit
  def write(cs: Array[Char], from: Int, to: Int): Unit
  def write(c1: Char, c2: Char): Unit
  def write(c1: Char, c2: Char, c3: Char): Unit
  def write(c1: Char, c2: Char, c3: Char, c4: Char): Unit
  def write(c1: Char, c2: Char, c3: Char, c4: Char, c5: Char): Unit
  def write(s: Short): Unit
  def write(s1: Short, s2: Short): Unit
  def write(s1: Short, s2: Short, s3: Short): Unit
  def write(s1: Short, s2: Short, s3: Short, s4: Short): Unit
}

// wrapper to implement the legacy Java API
final class WriteWriter(out: java.io.Writer) extends Write {
  override def write(s: String): Unit                           = out.write(s)
  override def write(c: Char): Unit                             = out.write(c.toInt)
  override def write(cs: Array[Char], from: Int, to: Int): Unit = {
    var i = from
    while (i < to) {
      write(cs(i))
      i += 1
    }
  }
  @inline override def write(c1: Char, c2: Char): Unit = {
    write(c1)
    write(c2)
  }
  @inline override def write(c1: Char, c2: Char, c3: Char): Unit = {
    write(c1)
    write(c2)
    write(c3)
  }
  @inline override def write(c1: Char, c2: Char, c3: Char, c4: Char): Unit = {
    write(c1)
    write(c2)
    write(c3)
    write(c4)
  }
  @inline override def write(c1: Char, c2: Char, c3: Char, c4: Char, c5: Char): Unit = {
    write(c1)
    write(c2)
    write(c3)
    write(c4)
    write(c5)
  }
  @inline override def write(s: Short): Unit = {
    write((s & 0xff).toChar)
    write((s >> 8).toChar)
  }
  @inline override def write(s1: Short, s2: Short): Unit = {
    write((s1 & 0xff).toChar)
    write((s1 >> 8).toChar)
    write((s2 & 0xff).toChar)
    write((s2 >> 8).toChar)
  }
  @inline override def write(s1: Short, s2: Short, s3: Short): Unit = {
    write((s1 & 0xff).toChar)
    write((s1 >> 8).toChar)
    write((s2 & 0xff).toChar)
    write((s2 >> 8).toChar)
    write((s3 & 0xff).toChar)
    write((s3 >> 8).toChar)
  }
  @inline override def write(s1: Short, s2: Short, s3: Short, s4: Short): Unit = {
    write((s1 & 0xff).toChar)
    write((s1 >> 8).toChar)
    write((s2 & 0xff).toChar)
    write((s2 >> 8).toChar)
    write((s3 & 0xff).toChar)
    write((s3 >> 8).toChar)
    write((s4 & 0xff).toChar)
    write((s4 >> 8).toChar)
  }
}

/**
 * A `Write` over `out` that buffers up to `bufferSize` characters and passes them on in blocks, always as
 * `out.write(buffer, 0, n)`. Unlike a [[WriteWriter]] over a `java.io.BufferedWriter`, it takes no lock per call, so it
 * must not be shared between threads. `flush` writes the buffered characters and flushes `out`; `close` writes them and
 * closes `out`. Characters still buffered when neither is called are lost.
 */
final class BufferedWrite(out: java.io.Writer, bufferSize: Int)
    extends Write
    with java.io.Flushable
    with AutoCloseable {
  require(bufferSize > 0, s"bufferSize must be positive, got $bufferSize")

  private val buffer: Array[Char] = new Array[Char](bufferSize)
  private var count: Int          = 0

  // like `BufferedWriter`, a failed `out.write` keeps the buffered characters
  private def drain(): Unit =
    if (count > 0) {
      out.write(buffer, 0, count)
      count = 0
    }

  override def write(c: Char): Unit = {
    if (count == bufferSize) drain()
    buffer(count) = c
    count += 1
  }

  override def write(s: String): Unit = {
    var from = 0
    val to   = s.length
    while (from < to) {
      if (count == bufferSize) drain()
      val length = Math.min(bufferSize - count, to - from)
      s.getChars(from, from + length, buffer, count)
      count += length
      from += length
    }
  }

  override def write(cs: Array[Char], from: Int, to: Int): Unit = {
    var i = from
    while (i < to) {
      if (count == bufferSize) drain()
      val length = Math.min(bufferSize - count, to - i)
      System.arraycopy(cs, i, buffer, count, length)
      count += length
      i += length
    }
  }

  override def write(c1: Char, c2: Char): Unit = {
    val i = count
    if (i + 2 <= bufferSize) {
      buffer(i) = c1
      buffer(i + 1) = c2
      count = i + 2
    } else {
      write(c1)
      write(c2)
    }
  }

  override def write(c1: Char, c2: Char, c3: Char): Unit = {
    val i = count
    if (i + 3 <= bufferSize) {
      buffer(i) = c1
      buffer(i + 1) = c2
      buffer(i + 2) = c3
      count = i + 3
    } else {
      write(c1)
      write(c2)
      write(c3)
    }
  }

  override def write(c1: Char, c2: Char, c3: Char, c4: Char): Unit = {
    val i = count
    if (i + 4 <= bufferSize) {
      buffer(i) = c1
      buffer(i + 1) = c2
      buffer(i + 2) = c3
      buffer(i + 3) = c4
      count = i + 4
    } else {
      write(c1)
      write(c2)
      write(c3)
      write(c4)
    }
  }

  override def write(c1: Char, c2: Char, c3: Char, c4: Char, c5: Char): Unit = {
    val i = count
    if (i + 5 <= bufferSize) {
      buffer(i) = c1
      buffer(i + 1) = c2
      buffer(i + 2) = c3
      buffer(i + 3) = c4
      buffer(i + 4) = c5
      count = i + 5
    } else {
      write(c1)
      write(c2)
      write(c3)
      write(c4)
      write(c5)
    }
  }

  override def write(s: Short): Unit =
    write((s & 0xff).toChar, (s >> 8).toChar)

  override def write(s1: Short, s2: Short): Unit =
    write((s1 & 0xff).toChar, (s1 >> 8).toChar, (s2 & 0xff).toChar, (s2 >> 8).toChar)

  override def write(s1: Short, s2: Short, s3: Short): Unit = {
    write(s1, s2)
    write(s3)
  }

  override def write(s1: Short, s2: Short, s3: Short, s4: Short): Unit = {
    write(s1, s2)
    write(s3, s4)
  }

  override def flush(): Unit = {
    drain()
    out.flush()
  }

  override def close(): Unit =
    try drain()
    finally out.close()
}
