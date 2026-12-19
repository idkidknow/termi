//| moduleDeps: [Stats.scala]

import termi.bench.Stats

def main(): Unit = {
  val binary = os.pwd / "out" / "bench" / "nativeLink.dest" / "fonts"
  val path = os.proc("fc-match", "-f", "%{file}", "monospace").call().out.text()
  println(path)
  println(
    "Median of 15 fresh processes in microseconds (open, ASCII 32-126, optional U+4E2D)"
  )
  for (mode <- Seq("fcft", "fontconfig", "direct")) {
    val times = Vector.fill(16) {
      os.proc(binary, mode, path)
        .call()
        .out
        .text()
        .trim
        .split("\\s+")
        .map(_.toDouble)
        .toVector
    }
    val medians = times.tail.transpose.map(column => Stats(column).median)
    println((mode +: medians.map(_.toString)).mkString(" "))
  }
}
