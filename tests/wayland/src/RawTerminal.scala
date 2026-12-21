package termi.testing

import Processes.*

object RawTerminal {
  def apply(
      sway: Sway,
      work: os.Path,
      config: Option[os.Path],
      capabilities: Boolean = false,
      environment: Map[String, String] = Map.empty,
  )(body: (String => String) => Unit): Unit = {
    os.makeDir.all(work)
    val ready = work / "ready"
    val request = work / "request"
    val reply = work / "reply"
    os.remove(ready)
    def exchange(data: String): String = {
      os.write(work / "in", data)
      replace(work / "in", request)
      await(s"PTY response to ${data.take(24)}")(os.exists(reply))
      val result = os.read(reply)
      os.remove(reply)
      result
    }
    val mode = if (capabilities) "capabilities" else "exchange"
    val args = Seq("--timings") ++ config.toSeq.flatMap(path =>
      Seq("-c", path.toString)
    ) ++ Seq(
      "-e",
      probe.toString,
      mode,
    )
    sway.terminalProcess(work, args, work / "stderr", sway.env ++ environment) {
      term =>
        await("focused raw terminal") {
          require(
            term.isAlive,
            "Terminal exited before the PTY probe was ready",
          )
          os.exists(ready) && sway.current().exists(_("focused").bool)
        }
        body(exchange)
        os.write(request, "")
        finish(term)
    }
  }
}
