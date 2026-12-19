package termi.pty

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths, StandardCopyOption}
import scala.collection.mutable
import scala.scalanative.posix.unistd
import scala.util.Using
import termi.{Clock, Descriptors}
import Tty.*

/** Run inside termi to time writes and replies on the same PTY. */
private object Live {
  private val proc = Paths.get("/proc", unistd.getppid().toString)
  private val tickMs = 1000.0 / unistd.sysconf(unistd._SC_CLK_TCK).toLong
  private val query = "\u001b[5n".getBytes(UTF_8)
  private val response = "\u001b[0n"
  private val samples =
    mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[Double]]
  private def add(key: String, value: Double): Unit =
    samples.getOrElseUpdate(key, mutable.ArrayBuffer.empty) += value

  private def text(file: java.nio.file.Path) =
    new String(Files.readAllBytes(file), UTF_8)
  private def elapsed(start: Long) = (Clock.now() - start) / 1e6

  private def cpuTicks: Long = {
    val stat = text(proc.resolve("stat"))
    val fields = stat.substring(stat.lastIndexOf(')') + 2).split(" ")
    fields(11).toLong + fields(12).toLong
  }

  private def resident: Double =
    text(proc.resolve("status")).linesIterator
      .find(_.startsWith("VmRSS:"))
      .get
      .split("\\s+")(1)
      .toDouble / 1024

  private def descriptors: Double =
    Using.resource(Files.list(proc.resolve("fd")))(_.count().toDouble)

  private def ping(data: Array[Byte]): Double = {
    val start = Clock.now()
    write(data)
    require(readExact(4) == response, "Unexpected PTY reply")
    elapsed(start)
  }

  private def resize(): String = {
    val report = new StringBuilder(readExact(5))
    require(report.toString == "\u001b[48;", report.toString)
    while (report.last != 't') report.append(readExact(1))
    report.toString
  }

  private def duringSave(start: Long, expect: String): Unit = {
    while (!readable(2)) {
      require(elapsed(start) < 3000, "No theme report during PTY input")
      val sent = Clock.now()
      write(query)
      val prefix = readExact(4)
      if (expect.startsWith(prefix)) {
        require(
          prefix + readExact(expect.length - 4) == expect && readExact(
            4
          ) == response
        )
        return
      }
      require(prefix == response, prefix)
      add("PTY during save ms", elapsed(sent))
    }
    require(readExact(expect.length) == expect)
  }

  private def reloads(count: Int, unique: Boolean, mode: String): Unit = {
    val config = Paths.get("config.toml")
    val initial = text(config)
    val white =
      initial.replace("background = \"#15191f\"", "background = \"#ffffff\"")
    require(white != initial, "Reloads need the example background")
    val light =
      if (mode == "font") white.replace("\nsize = 16 ", "\nsize = 22 ")
      else white
    ping("\u001b[?2031h\u001b[5n".getBytes(UTF_8))
    var grid = ""
    if (mode == "font") {
      require(light != white, "Font tests need the example font size")
      write("\u001b[?2048h")
      grid = resize()
    }
    val payload = (("abcdefg" * 10 + "\r\n") * 200).getBytes(UTF_8)
    if (mode == "flood") Descriptors.nonblocking(1)
    var written = 0L
    val before = cpuTicks
    val began = Clock.now()
    for (i <- 0 until count) {
      val value = if (i % 2 == 0) light else initial
      val content = if (unique) value + s"\n# edit $i\n" else value
      val tmp = if (i % 4 < 2) Paths.get("new.toml") else config
      Files.write(tmp, content.getBytes(UTF_8))
      if (tmp != config)
        Files.move(
          tmp,
          config,
          StandardCopyOption.ATOMIC_MOVE,
          StandardCopyOption.REPLACE_EXISTING,
        )
      val start = Clock.now()
      val expect = if (i % 2 == 0) "\u001b[?997;2n" else "\u001b[?997;1n"
      if (mode == "flood") {
        while (!readable(200, watchOutput = true)) {
          require(
            elapsed(start) < 3000,
            "No theme report during continuous output",
          )
          val n = Descriptors.write(1, payload, 0, payload.length)
          require(n >= 0)
          written += n
        }
      }
      if (mode == "mixed" && i % 2 == 1) duringSave(start, expect)
      else {
        val received = readExact(expect.length)
        require(received == expect, received)
        add("save to DSR ms", elapsed(start))
        if (mode == "font") {
          val updated = resize()
          require(grid != updated)
          grid = updated
          add("save to resize ms", elapsed(start))
        }
      }
      if (Set(1, 5, 20, 100, count).contains(i + 1)) {
        val label = if (i == 0) "1 save" else s"${i + 1} saves"
        add(s"RSS after $label MiB", resident)
        add(s"FDs after $label", descriptors)
      }
    }
    if (mode == "flood")
      add("throughput MiB/s", written / 1048576.0 * 1000 / elapsed(began))
    add("CPU ms/save", (cpuTicks - before) * tickMs / count)
  }

  def run(
      count: Int,
      unique: Boolean,
      mode: String,
      emptyHistory: Boolean,
  ): Unit = {
    ping("ready\r\n\u001b[5n".getBytes(UTF_8))
    val start = Clock.now()
    while (!text(Paths.get("timings")).contains("first-swap")) {
      require(elapsed(start) < 6000, "No first swap")
      Thread.sleep(20)
    }
    Thread.sleep(300)
    val before = cpuTicks
    val rss = resident
    val fds = descriptors
    Thread.sleep(2000)
    add("idle CPU ms/2s", (cpuTicks - before) * tickMs)
    add("RSS MiB", rss)
    add("file descriptors", fds)
    for (_ <- 0 until 300) add("PTY ms", ping(query))
    if (!emptyHistory) {
      val bulk = Array.fill[Byte](4096)('x'.toByte) ++ query
      for (_ <- 0 until 300) add("PTY + 4 KiB ms", ping(bulk))
    }
    add("RSS after PTY MiB", resident)
    if (count > 0) reloads(count, unique, mode)
    save(
      "result",
      samples.iterator
        .map { case (key, values) =>
          s"$key\t${values.mkString(" ")}"
        }
        .mkString("\n"),
    )
  }
}
