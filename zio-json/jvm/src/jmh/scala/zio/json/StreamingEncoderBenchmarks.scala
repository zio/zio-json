package zio.json

import org.openjdk.jmh.annotations._
import zio.json.TestUtils._
import zio.json.data.twitter._
import zio.stream.ZStream
import zio.{ Chunk, Runtime, Unsafe }

import java.util.concurrent.TimeUnit

/**
 * Streaming many records through `encodeJsonLinesPipeline`. The score includes a `Runtime.unsafe.run` round trip and
 * the stream machinery, so read it as the cost of the whole pipeline, not of the encoder alone.
 *
 * jmh:run -i 5 -wi 5 -f1 -prof gc StreamingEncoder.*
 */
@State(Scope.Thread)
@Warmup(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Fork(value = 1)
class StreamingEncoderBenchmarks {
  var tweets: Chunk[Tweet] = _

  private[this] val runtime = Runtime.default

  @Setup
  def setup(): Unit = {
    val decoded = getResourceAsString("twitter_api_response.json").fromJson[List[Tweet]].toOption.get
    tweets = Chunk.fromIterable(List.fill(1000 / decoded.size + 1)(decoded).flatten.take(1000))

    assert(encodeJsonLines() == tweets.map(_.toJson.length + 1).sum.toLong)
  }

  /** 1000 tweets as JSON Lines. */
  @Benchmark
  def encodeJsonLines(): Long =
    Unsafe.unsafe { implicit u: Unsafe =>
      runtime.unsafe
        .run(ZStream.fromChunk(tweets).via(JsonEncoder[Tweet].encodeJsonLinesPipeline).runCount)
        .getOrThrow()
    }
}
