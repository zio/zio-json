package zio.json

import zio._
import zio.stream._

import java.io.{ File, IOException }
import java.util.concurrent.FutureTask

object TestUtils {
  def writeFile(path: String, s: String): Unit = {
    val bw = new java.io.BufferedWriter(new java.io.FileWriter(path))
    bw.write(s)
    bw.close()
  }

  def getResourceAsString(res: String): String = {
    val is = getClass.getClassLoader.getResourceAsStream(res)
    try {
      val baos        = new java.io.ByteArrayOutputStream()
      val data        = Array.ofDim[Byte](2048)
      var len: Int    = 0
      def read(): Int = { len = is.read(data); len }
      while (read() != -1)
        baos.write(data, 0, len)
      baos.toString("UTF-8")
    } finally is.close()
  }

  def getResourceAsStringM(res: String): ZIO[Any, IOException, String] =
    ZStream
      .fromResource(res)
      .via(ZPipeline.utf8Decode)
      .run(ZSink.foldLeftChunks("")((acc, c) => acc ++ c.mkString))

  def getResourcePaths(folderPath: String): ZIO[Any, IOException, Vector[String]] =
    ZIO.attemptBlockingIO {
      val url    = getClass.getClassLoader.getResource(folderPath)
      val folder = new File(url.getPath)

      folder.listFiles.toVector.map(p => folder.toPath.relativize(p.toPath).toString)
    }

  /**
   * Runs `body` on a new thread that has a stack of `megabytes` MB.
   *
   * How deep a decoder can recurse on the default stack depends on the JVM and on what the JIT has compiled so far, so
   * a test that decodes a deeply nested document has to choose its stack size.
   */
  def onThreadWithStackOf[A](megabytes: Int)(body: => A): UIO[A] =
    ZIO.succeedBlocking {
      val task   = new FutureTask[A](() => body)
      val thread = new Thread(null, task, "test-with-own-stack", megabytes * 1024L * 1024L)
      thread.start()
      task.get()
    }

  def asChars(str: String): CharSequence =
    new zio.json.internal.FastCharSequence(str.toCharArray)

  def getResourceAsReader(res: String): zio.json.internal.RetractReader =
    new zio.json.internal.WithRetractReader(
      new java.io.InputStreamReader(
        getClass.getClassLoader.getResourceAsStream(res),
        "UTF-8"
      )
    )

}
