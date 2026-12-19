//| moduleDeps: [Stats.scala]

import mainargs.arg
import termi.bench.Stats

private val plain = "0123456789abcdefghijklmnopqrstuvwxyz" * 2 + "\r\n"
private val command =
  "\u001b]7;file://host/src%20dir\u001b\\\u001b]133;A\u0007$ \u001b]133;B\u0007make\r\n" +
    "\u001b]133;C;cmdline_url=make\u001b\\"
private val done = "\u001b]133;D;0\u0007"
private val workloads = Seq(
  "ascii" -> plain,
  "sgr" -> "\u001b[1;31mred\u001b[m and \u001b[38;2;50;130;250mtruecolor\u001b[m\r\n",
  "unicode" -> "中文かな한글 e\u0301 ❤️ 🇨🇳 👍🏽 👩‍💻 👨‍👩‍👧‍👦\r\n",
  "shell" -> (command + "Nothing to do\r\n" + done),
  "log" -> (command + plain * 880 + done),
)

def main(
    @arg(short = 'n') samples: Int = 5,
    binary: String = "out/tests/vtprobe/nativeLink.dest/vtprobe",
    @arg(doc =
      "Alternate measurements with a second vtprobe"
    ) reference: Option[String] = None,
): Unit = {
  require(samples > 0, "-n must be positive")
  val binaries = Seq("current" -> binary) ++ reference.map("previous" -> _)
  val dir = os.temp.dir()
  val rss = dir / "peak-kib"
  println(
    "80x24, history=5000, ~64 KiB feeds, 1 warm-up + 64 measured per process"
  )
  try
    for ((label, line) <- workloads) {
      val data =
        (line * (65536 / line.getBytes("UTF-8").length)).getBytes("UTF-8")
      val path = dir / label
      os.write(path, data)
      val measured = for {
        i <- 0 until samples
        (key, program) <- Stats.alternate(binaries, i)
      } yield {
        val result =
          os.proc("time", "-f", "%M", "-o", rss, program, path, "64").call()
        val Array(ns, rows) = result.out.text().trim.split("\\s+").map(_.toLong)
        require(rows == 5000, s"$key returned $rows history rows")
        (
          key,
          64.0 * data.length / (1 << 20) * 1e9 / ns,
          os.read(rss).trim.toDouble / 1024,
        )
      }
      for ((key, _) <- binaries) {
        val runs = measured.filter(_._1 == key)
        val rate = Stats(runs.map(_._2)).median
        val memory = Stats(runs.map(_._3)).median
        println(
          f"$label%-8s $key%-8s median of $samples%d: $rate%.2f MiB/s, $memory%.1f MiB peak RSS"
        )
      }
    }
  finally os.remove.all(dir)
}
