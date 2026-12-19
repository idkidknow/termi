//| moduleDeps: [Stats.scala, //tests.wayland]

import java.util.concurrent.TimeUnit
import mainargs.{arg, Flag, Leftover}
import scala.collection.mutable
import termi.bench.{Measurements, Stats}
import termi.testing.Sway
import termi.testing.Processes.*

private final case class Launch(
    config: Option[String],
    hold: Double,
    bash: Boolean,
    input: Boolean,
) {
  def sample(
      sway: Sway,
      path: os.Path,
      work: os.Path,
  ): (Map[String, Double], String) = {
    val timings = mutable.LinkedHashMap.empty[String, Double]
    var origin: Option[Long] = None
    var renderer = "unknown"
    val options = config.toSeq.flatMap(file =>
      Seq("--config", os.Path(file, os.pwd).toString)
    )
    val command =
      if (bash) Seq("bash", "--noprofile", "--norc", "-i")
      else Seq("sh", "-c", s"printf 'ready\\n'; exec sleep $hold")
    val env =
      if (bash)
        sway.env ++ Map(
          "TMOUT" -> (if (input) "0" else "1"),
          "HISTFILE" -> "/dev/null",
          "PS1" -> "ready $ ",
          "PROMPT_COMMAND" -> "",
        )
      else sway.env
    val args =
      Seq(path.toString, "--timings") ++ options ++ Seq("-e") ++ command
    val process =
      builder(args, work, env).redirectError(ProcessBuilder.Redirect.PIPE)
    val before = System.nanoTime()
    using(process.start()) { term =>
      Thread.startVirtualThread(() => {
        if (!term.waitFor(30, TimeUnit.SECONDS)) {
          System.err.println(s"Timed out measuring $path")
          term.destroyForcibly()
        }
        ()
      })
      val reader = term.errorReader()
      for (
        line <- Iterator.continually(reader.readLine()).takeWhile(_ != null)
      ) {
        val now = System.nanoTime()
        line match {
          case s"termi origin $ns ns" => origin = Some(ns.toLong)
          case s"termi renderer $name" => renderer = name
          case s"termi $key $us us" =>
            // The compositor can deliver presentation feedback well after refresh.
            val stamp = origin.fold(now)(_ + us.toLong * 1000)
            timings(key) = (stamp - before) / 1e6
            if (key == "first-commit") timings("internal") = us.toDouble / 1000
            else if (key == "config" && timings.contains("main"))
              timings("config-duration") = timings("config") - timings("main")
            else if (key == "presented" && input) {
              timings("command-result") = (sway.firstCommand(
                term.pid(),
                work,
                timeoutMs = 6000,
              ) - before) / 1e6
              if (timings.contains("first-swap")) sway.command("exit")
            } else if (
              key == "first-swap" && timings.contains("command-result")
            )
              sway.command("exit")
          case other => println(other)
        }
      }
      val status = term.waitFor()
      require(status == 0, s"$path exited $status with timings $timings")
      require(
        timings.contains("content-commit"),
        s"Missing content frame: $timings",
      )
      require(
        !input || timings.contains("command-result"),
        "No presentation feedback for input test",
      )
    }
    (scala.collection.immutable.VectorMap.from(timings), renderer)
  }
}

def main(
    @arg(short = 'n') samples: Int = 10,
    warmup: Int = 1,
    config: Option[String] = None,
    @arg(doc = "Fixed-output lifetime in seconds (default 0.4)") hold: Option[
      Double
    ] = None,
    @arg(doc =
      "Interactive Bash without startup files, idle for 1s unless testing input"
    ) bash: Flag = Flag(),
    @arg(doc =
      "Type a command after presentation, requires --bash"
    ) input: Flag = Flag(),
    verbose: Flag = Flag(),
    executables: Leftover[String],
): Unit = {
  require(
    samples > 0 && warmup >= 0 && hold.forall(t => t > 0 && t < 9),
    "Invalid samples, warmup or hold",
  )
  require(!input.value || bash.value, "--input needs --bash")
  require(
    !bash.value || hold.isEmpty,
    "--bash and --hold are mutually exclusive",
  )
  val paths =
    if (executables.value.isEmpty) Seq(terminal)
    else executables.value.map(os.Path(_, os.pwd))
  val results = paths.map(_ -> new Measurements).toMap
  val renderers = mutable.Map.empty[os.Path, String]
  val launch = Launch(config, hold.getOrElse(0.4), bash.value, input.value)
  Sway.isolated(testFonts = false) { sway =>
    def measure(): Unit = for (
      i <- -warmup until samples; path <- Stats.alternate(paths, i)
    ) {
      val (data, renderer) =
        if (input.value) temporary(dir => launch.sample(sway, path, dir))
        else launch.sample(sway, path, os.pwd)
      renderers(path) = renderer
      if (verbose.value)
        println(s"$path $i " + data.map((k, v) => f"$k%s=$v%.2f").mkString(" "))
      if (i >= 0) data.foreach((key, v) => results(path).add(key, v))
    }
    if (input.value) sway.persistentKeyboard(measure()) else measure()
  }
  for (path <- paths) {
    val values = results(path)
    val child = if (bash.value) "interactive Bash" else "fixed output"
    println(s"\n$path   ${renderers(path)}   $child")
    println("milliseconds            n      min   median      p95")
    for ((name, s) <- values.results)
      println(
        f"$name%-20s ${s.size}%4d ${s.min}%8.2f ${s.median}%8.2f ${s.p95}%8.2f"
      )
    if (values.count("first-swap") != samples)
      println(
        "Some processes exited before the first GL swap. Increase --hold for slow drivers."
      )
    if (values.count("presented") != samples)
      println(
        "Some launches lack presentation feedback. Commit and frame callback times measure other events."
      )
  }
}
