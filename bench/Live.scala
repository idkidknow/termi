//| moduleDeps: [Stats.scala, //tests.wayland]

import mainargs.{arg, Flag, Leftover}
import termi.bench.{Measurements, Stats}
import termi.testing.Sway
import termi.testing.Processes.*

def main(
    @arg(short = 'n') samples: Int = 5,
    reloads: Int = 0,
    @arg(doc = "Write a different TOML source on every save") unique: Flag =
      Flag(),
    @arg(
      name = "empty-history",
      doc = "Skip the 4 KiB writes before saving",
    ) emptyHistory: Flag = Flag(),
    @arg(doc = "Alternate font sizes and await grid reflow") font: Flag =
      Flag(),
    @arg(doc = "Fill the PTY between saves") flood: Flag = Flag(),
    @arg(doc = "Wait for each change without extra PTY traffic") quiet: Flag =
      Flag(),
    config: String = "config.example.toml",
    executables: Leftover[String],
): Unit = {
  val modes = Seq("font" -> font, "flood" -> flood, "quiet" -> quiet).collect {
    case (name, flag) if flag.value => name
  }
  require(modes.size <= 1, "Choose at most one of --font, --flood and --quiet")
  require(
    samples > 0 && reloads >= 0,
    "Expected positive samples and a nonnegative reload count",
  )
  require(
    reloads > 0 || (modes.isEmpty && !unique.value),
    "Traffic modes and --unique require --reloads",
  )
  val mode = modes.headOption.getOrElse("mixed")
  val paths = executables.value.map(os.Path(_, os.pwd))
  require(paths.nonEmpty, "Provide at least one termi executable")
  val results = paths.map(_ -> new Measurements).toMap
  val settings = os.read.bytes(os.Path(config, os.pwd))

  Sway.isolated(testFonts = false) { sway =>
    for (i <- 0 until samples; path <- Stats.alternate(paths, i)) {
      temporary { work =>
        os.write(work / "config.toml", settings)
        val log = work / "timings"
        val args = Seq(
          path.toString,
          "--timings",
          "-c",
          "config.toml",
          "-e",
          probe.toString,
          "live",
          reloads.toString,
          unique.value.toString,
          mode,
          emptyHistory.value.toString,
        )
        using(builder(args, work, sway.env).redirectError(log.toIO).start()) {
          term =>
            try finish(term, timeout = 30 + math.ceil(reloads * 0.3).toInt)
            catch {
              case e: AssertionError =>
                System.err.println(os.read(log))
                if (os.exists(work / "error"))
                  System.err.println(os.read(work / "error"))
                throw e
            }
        }
        for (line <- os.read.lines(work / "result")) {
          val Array(metric, values) = line.split("\t", 2)
          values
            .split(" ")
            .foreach(value => results(path).add(metric, value.toDouble))
        }
      }
    }
  }
  for (path <- paths) {
    println(path)
    for ((metric, stats) <- results(path).results)
      println(
        f"$metric%-25s n=${stats.size}%5d median=${stats.median}%9.3f p95=${stats.p95}%9.3f"
      )
  }
}
