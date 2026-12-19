package termi.vt

import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Paths}
import java.util.Base64
import termi.{Clock, Platform}

object Probe {
  def main(args: Array[String]): Unit = {
    Platform.initialize()
    val input = Files.readAllBytes(Paths.get(args(0)))
    val s = new Screen(80, 24, 5000)
    s.resize(80, 24, 10, 22) // Same cell metrics as the differential reference.
    s.focus(true)
    def feed(): Unit = s.feed(input, input.length)
    if (args.length == 2) {
      val count = args(1).toInt
      feed()
      val start = Clock.now()
      var i = 0
      while (i < count) { feed(); i += 1 }
      val elapsed = Clock.now() - start
      println(s"$elapsed ${s.page.history}")
    } else {
      feed()
      s.finishInput()
      val reply = new ByteArrayOutputStream
      s.output.flush { (bytes, start, length) =>
        reply.write(bytes, start, length)
        length
      }
      val p = s.page
      println(s"${p.x} ${p.y}")
      println(Base64.getEncoder.encodeToString(reply.toByteArray))
      for (row <- 0 until p.rows) {
        val start = (p.live + row) * p.cols
        println(p.selection(start, start + p.cols - 1))
      }
    }
  }
}
