package zio.json.internal

import zio.test.Assertion._
import zio.test._

import java.io.StringWriter

object BufferedWriteSpec extends ZIOSpecDefault {
  val spec: Spec[Environment, Any] = suite("BufferedWrite")(
    test("writes the same characters as a WriteWriter, in full blocks from offset 0") {
      check(Gen.listOfBounded(0, 200)(genCall), Gen.int(1, 32)) { (calls, bufferSize) =>
        val expected  = new StringWriter()
        val reference = new WriteWriter(expected)
        calls.foreach(_.replay(reference))

        val recording = new RecordingWriter
        val write     = new BufferedWrite(recording, bufferSize)
        calls.foreach(_.replay(write))
        write.flush()

        assert(recording.text.toString)(equalTo(expected.toString)) &&
        assert(recording.writes.map(_._1))(forall(equalTo(0))) &&
        assert(recording.writes.dropRight(1).map(_._2))(forall(equalTo(bufferSize))) &&
        assert(recording.writes.map(_._2))(forall(isGreaterThan(0)))
      }
    },
    test("flush and close write the buffered characters, then flush or close the underlying writer") {
      val recording = new RecordingWriter
      val write     = new BufferedWrite(recording, 16)
      write.write("ab")
      val beforeFlush = recording.text.toString
      write.flush()
      write.write('c')
      write.close()

      assert(beforeFlush)(isEmptyString) &&
      assert(recording.text.toString)(equalTo("abc")) &&
      assert(recording.flushes)(equalTo(1)) &&
      assert(recording.closed)(isTrue)
    }
  )

  private final class RecordingWriter extends java.io.Writer {
    val text: java.lang.StringBuilder = new java.lang.StringBuilder
    var writes: Vector[(Int, Int)]    = Vector.empty
    var flushes: Int                  = 0
    var closed: Boolean               = false

    override def write(cs: Array[Char], offset: Int, length: Int): Unit = {
      writes :+= (offset -> length)
      text.append(cs, offset, length)
      ()
    }
    override def flush(): Unit = flushes += 1
    override def close(): Unit = closed = true
  }

  /** One call on `Write`, as an encoder makes it. */
  private sealed trait Call {
    def replay(out: Write): Unit
  }
  private final case class OneChar(c: Char) extends Call {
    def replay(out: Write): Unit = out.write(c)
  }
  private final case class Text(s: String) extends Call {
    def replay(out: Write): Unit = out.write(s)
  }
  private final case class CharRange(prefix: String, s: String, suffix: String) extends Call {
    def replay(out: Write): Unit = out.write((prefix + s + suffix).toCharArray, prefix.length, prefix.length + s.length)
  }
  private final case class TwoChars(c1: Char, c2: Char) extends Call {
    def replay(out: Write): Unit = out.write(c1, c2)
  }
  private final case class ThreeChars(c1: Char, c2: Char, c3: Char) extends Call {
    def replay(out: Write): Unit = out.write(c1, c2, c3)
  }
  private final case class FourChars(c1: Char, c2: Char, c3: Char, c4: Char) extends Call {
    def replay(out: Write): Unit = out.write(c1, c2, c3, c4)
  }
  private final case class FiveChars(c1: Char, c2: Char, c3: Char, c4: Char, c5: Char) extends Call {
    def replay(out: Write): Unit = out.write(c1, c2, c3, c4, c5)
  }
  private final case class OneShort(s: Short) extends Call {
    def replay(out: Write): Unit = out.write(s)
  }
  private final case class TwoShorts(s1: Short, s2: Short) extends Call {
    def replay(out: Write): Unit = out.write(s1, s2)
  }
  private final case class ThreeShorts(s1: Short, s2: Short, s3: Short) extends Call {
    def replay(out: Write): Unit = out.write(s1, s2, s3)
  }
  private final case class FourShorts(s1: Short, s2: Short, s3: Short, s4: Short) extends Call {
    def replay(out: Write): Unit = out.write(s1, s2, s3, s4)
  }

  // surrogate pairs only inside whole strings, as encoders write them, so a block boundary may split a pair but a call
  // never does
  private val genChar: Gen[Any, Char]   = Gen.unicodeChar
  private val genText: Gen[Any, String] =
    Gen.listOfBounded(0, 40)(Gen.oneOf(genChar.map(_.toString), Gen.const("\uD83D\uDE00"))).map(_.mkString)
  // a `Short` packs two chars, low byte first
  private val genShort: Gen[Any, Short] =
    (Gen.char('\u0000', '\u00ff') <*> Gen.char('\u0000', '\u007f')).map { case (low, high) =>
      ((high << 8) | low).toShort
    }

  private val genCall: Gen[Any, Call] = Gen.oneOf(
    genChar.map(OneChar(_)),
    genText.map(Text(_)),
    (genText <*> genText <*> genText).map { case (p, s, q) => CharRange(p, s, q) },
    (genChar <*> genChar).map { case (c1, c2) => TwoChars(c1, c2) },
    (genChar <*> genChar <*> genChar).map { case (c1, c2, c3) => ThreeChars(c1, c2, c3) },
    (genChar <*> genChar <*> genChar <*> genChar).map { case (c1, c2, c3, c4) => FourChars(c1, c2, c3, c4) },
    (genChar <*> genChar <*> genChar <*> genChar <*> genChar).map { case (c1, c2, c3, c4, c5) =>
      FiveChars(c1, c2, c3, c4, c5)
    },
    genShort.map(OneShort(_)),
    (genShort <*> genShort).map { case (s1, s2) => TwoShorts(s1, s2) },
    (genShort <*> genShort <*> genShort).map { case (s1, s2, s3) => ThreeShorts(s1, s2, s3) },
    (genShort <*> genShort <*> genShort <*> genShort).map { case (s1, s2, s3, s4) => FourShorts(s1, s2, s3, s4) }
  )
}
