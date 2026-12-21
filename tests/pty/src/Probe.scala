package termi.pty

import java.nio.file.{Files, Paths, StandardOpenOption}
import scala.io.StdIn
import scala.scalanative.posix.{fcntl, signal, unistd}
import scala.scalanative.unsafe.*
import Tty.*

object Probe {
  def main(args: Array[String]): Unit = args.toList match {
    case Nil =>
      require((0 to 2).forall(fd => unistd.isatty(fd) == 1))
      save(
        "env",
        Seq("TERM", "COLORTERM", "TERM_PROGRAM", "TERM_PROGRAM_VERSION")
          .map(sys.env)
          .mkString("\n"),
      )
    case "session" :: Nil =>
      val pid = unistd.getpid()
      require(
        Seq(unistd.getsid(0), unistd.getpgrp(), unistd.tcgetpgrp(0))
          .forall(_ == pid)
      )
      require(
        (0 to 2).map(fd => fromCString(unistd.ttyname(fd))).distinct.size == 1
      )
      require(size().cols > 0)
      val tty = fcntl.open(c"/dev/tty", fcntl.O_RDWR)
      require(tty >= 0)
      unistd.close(tty)
    case "terminfo" :: Nil =>
      save("term", sys.env("TERM"))
      save("dirs", sys.env("TERMINFO_DIRS"))
    case "configured" :: values =>
      save(
        "state",
        ((sys.props("user.dir") +: values) ++ Seq(
          sys.env("TERM"),
          sys.env("TEST_VALUE"),
        )).mkString("\n"),
      )
      save("initial", size().grid)
      write(
        "\u001b]2;ignored\u0007\u001b[2J\u001b[H\u001b[41m \u001b[102m \u001b[0m\ncopyword here\na中b\n"
      )
      val input = StdIn.readLine()
      save("size", size().grid)
      save("line", input)
      sys.exit(31)
    case "override" :: Nil => save("override", sys.env("TEST_VALUE"))
    case "transparent" :: Nil =>
      write("\u001b[?1049h\u001b[?1049l\u001b[41m \u001b[0m\n")
      StdIn.readLine()
    case "scroll" :: Nil =>
      StdIn.readLine()
      save("scroll-size", size().grid)
      StdIn.readLine()
      write("\u001b[?25l\u001b[3J\u001b[2J\u001b[H")
      sendFile("rows")
      save("rows-ready")
      StdIn.readLine()
    case "links" :: enabled :: Nil => links(enabled.toBoolean)
    case "render" :: Nil => withMode(raw = false)(render())
    case "exchange" :: Nil => withMode(raw = true)(exchange())
    case "capabilities" :: Nil =>
      Terminfo.saveCapabilities()
      withMode(raw = true)(exchange())
    case "keyboard" :: Nil => withMode(raw = true)(keyboard())
    case "sizes" :: Nil => withMode(raw = true)(sizes())
    case "capture" :: Nil => withMode(raw = true)(capture())
    case "live" :: count :: unique :: mode :: empty :: Nil =>
      try
        withMode(raw = true)(
          Live.run(count.toInt, unique.toBoolean, mode, empty.toBoolean)
        )
      catch {
        case e: Exception =>
          save("error", e.toString + "\n" + e.getStackTrace.mkString("\n"))
          throw e
      }
    case "close" :: ignore :: Nil =>
      if (ignore.toBoolean) signal.signal(signal.SIGHUP, signal.SIG_IGN)
      save("pid", unistd.getpid().toString)
      Thread.sleep(20000)
    case "page" :: Nil =>
      sendFile("page")
      StdIn.readLine()
    case "https://example.test/ok" :: Nil =>
      save("open-ok", unistd.getpid().toString)
    case "https://example.test/fail?token=private" :: Nil =>
      System.err.println("private diagnostic")
      sys.exit(4)
    case "https://example.test/signal" :: Nil =>
      signal.kill(unistd.getpid(), signal.SIGTERM)
    case "https://example.test/hold" :: Nil =>
      save("open-started")
      val release = Paths.get("release-open")
      val deadline = System.nanoTime() + 20000000000L
      while (!Files.exists(release) && System.nanoTime() < deadline)
        Thread.sleep(10)
      if (Files.exists(release)) save("open-finished")
    case values if sys.env.contains("OPENED") =>
      Files.write(
        Paths.get(sys.env("OPENED")),
        s"${args.length} ${values.head}\n".getBytes("UTF-8"),
        StandardOpenOption.APPEND,
      )
    case _ => sys.error("Unknown PTY probe")
  }

  private def links(enabled: Boolean): Unit = {
    sendFile("links")
    if (enabled) {
      while (!Files.exists(Paths.get("replace-link"))) Thread.sleep(10)
      write(
        "\u001b[3;1H\u001b]8;;https://changed.example.test/\u0007中文 label\u001b]8;;\u0007"
      )
      write("\u001b[1;1H\u001b[48;2;99;12;155m \u001b[0m")
    }
    StdIn.readLine()
    write("\u001b[3;1H\u001b[2Kchanged")
    StdIn.readLine()
    if (enabled) withMode(raw = false) {
      write(
        "\u001b[?1000h\u001b[?1006h\u001b[5;1H\u001b[48;2;77;12;155m \u001b[0m"
      )
      save("link-reports", StdIn.readLine())
    }
  }

  private def render(): Unit = {
    sendFile("initial")
    var running = true
    while (running) StdIn.readLine() match {
      case "q" | null => running = false
      case "blink" => write("\u001b[5 q")
      case "steady" => write("\u001b[6 q")
      case file @ ("initial" | "hold" | "again" | "release" | "timeout" |
          "more") =>
        sendFile(file)
        save(file + ".done")
      case other => sys.error(s"Unknown frame $other")
    }
  }

  private def exchange(): Unit = {
    save("ready")
    val request = Paths.get("request")
    while (true) {
      while (!Files.exists(request)) Thread.sleep(10)
      val data = Files.readAllBytes(request)
      Files.delete(request)
      if (data.isEmpty) return
      // A DSR delimits each response, including commands that send nothing.
      write(data ++ "\u001b[5n".getBytes("UTF-8"))
      save("reply", until("\u001b[0n").dropRight(4))
    }
  }

  private def keyboard(): Unit = {
    def mode(name: String, change: String): Unit = {
      write(change + "\u001b[?u\u001b[5n")
      save(name, until("\u001b[0n"))
    }
    mode("negotiated", "\u001b[>3u")
    save("events", until("\r"))
    mode("enhanced", "\u001b[>27u")
    save("text-events", until("\u001b[13;1:3u"))
    mode("restored", "\u001b[<2u")
    save("legacy", until("\t"))
  }

  private def sizes(): Unit = {
    val initial = size()
    write("\u001b[?2048h")
    try
      for (
        name <- Seq(
          "before",
          "zoom",
          "reset",
          "fractional",
          "double",
          "restored",
          "after",
        )
      ) {
        var matched = false
        var current = initial
        while (!matched) {
          val report = until("t")
          require(report.startsWith("\u001b[48;"), report)
          // Scale and surface extents can arrive in separate events.
          if (Set("fractional", "double", "restored").contains(name))
            Thread.sleep(75)
          current = size()
          matched =
            (name != "restored" || current == initial) && report == current.report
        }
        val Tty.Size(rows, cols, width, height) = current
        require(
          width > 0 && height > 0 && width % cols == 0 && height % rows == 0
        )
        write("\u001b[14t\u001b[16t\u001b[18t")
        require(until("t") == s"\u001b[4;$height;${width}t")
        require(until("t") == s"\u001b[6;${height / rows};${width / cols}t")
        require(until("t") == s"\u001b[8;$rows;${cols}t")
        if (name == "before")
          write(Terminfo("tsl") + "termi-test" + Terminfo("fsl"))
        else if (name == "zoom") write(Terminfo("dsl"))
        save(name, current.grid)
      }
    finally write("\u001b[?2048l")
  }

  private def capture(): Unit = {
    try {
      write(
        Terminfo.params("XM", 1) + Terminfo.params("cup", 1, 3) + Terminfo("u7")
      )
      require(until("R") == "\u001b[2;4R")
      write(Terminfo("BE"))
      save("raw")
      save("captured", until(Terminfo("PE")))
    } finally write(Terminfo.params("XM", 0) + Terminfo("BD"))
  }
}
