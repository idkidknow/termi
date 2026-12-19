package termi.vt

import scala.util.Random

class ShellSuite extends VtSuite {
  import ShellIntegration.Kind

  private def osc(body: String): String = "\u001b]" + body + "\u001b\\"
  private def mark(body: String): String = osc("133;" + body)
  private def dir(uri: String): String = osc("7;" + uri)
  private val prompt = mark("A") + "$ " + mark("B")
  private val start = mark("C")
  private val done = mark("D;0")
  private def command(n: Int, status: Int = 0): String =
    prompt + s"run $n\r\n" + start + s"answer $n\r\n" + mark(s"D;$status")

  extension (s: Screen) {
    private def last: Option[String] = s.shell.lastOutput.map(_.text(s.page))
    private def atOutput(row: Long, col: Int): Option[String] =
      s.shell.outputAt(row, col).map(_.text(s.page))
    private def jump(next: Boolean = false, failed: Boolean = false): Long = {
      s.page.scroll(s.shell.promptDelta(next, failed))
      s.page.top
    }
  }

  test("OSC 7 keeps host and path separate and decodes UTF-8 exactly once") {
    val s = new Screen(20, 3, 4)
    s.split(dir("file://build-host/a%20b/%E4%B8%AD文/+%2520%23%3F"))
    assertEquals(
      s.shell.directory,
      Some(WorkingDirectory("build-host", "/a b/中文/+%20#?")),
    )
    s.split("\u001b]7;file:///one/🚀\u0007")
    assertEquals(s.shell.directory, Some(WorkingDirectory("", "/one/🚀")))
    s.write(dir("file:/tmp/%25"))
    assertEquals(s.shell.directory, Some(WorkingDirectory("", "/tmp/%")))
    s.write(dir("kitty-shell-cwd://work/tmp/a b%20#?"))
    assertEquals(
      s.shell.directory,
      Some(WorkingDirectory("work", "/tmp/a b%20#?")),
    )
    s.write(dir("file://[::1]/"))
    assertEquals(s.shell.directory, Some(WorkingDirectory("[::1]", "/")))
    assertEquals(s.cell(0), Cell.empty)
    assertEquals(s.page.cursor, 0)
    assertEquals(s.drain(), "")
  }

  test(
    "malformed, cancelled and oversized OSC reports cannot replace a directory"
  ) {
    val s = new Screen(16, 2, 0)
    s.write(dir("file:///ok"))
    val valid = s.shell.directory
    for (
      uri <- Seq(
        "",
        "?",
        "file:relative",
        "file://host",
        "file://user@host/x",
        "file://host:33/x",
        "file:///a?b",
        "file:///a#b",
        "https://a/b",
        "file:///%",
        "file:///%2x",
        "file:///%FF",
        "file:///%E2%82",
        "file:///%00",
        "file:///%0a",
        "file:///%7F",
        "file:///%c2%80",
        "file:///a\u0000b",
        "file:///a\u007fb",
        "file:///a\u0085b",
        "file:///" + "z" * 9000,
      )
    ) {
      s.split(dir(uri))
      assertEquals(s.shell.directory, valid, uri.take(32))
    }
    s.split("\u001b]7;file:///ignored\u0018ok")
    assertEquals(s.shell.directory, valid)
    assertEquals(s.page.selection(0, 1), "ok")
    assertEquals(s.drain(), "")
  }

  test(
    "prompt, input, output and exit boundaries are invisible and share the execution directory"
  ) {
    val s = new Screen(20, 4, 10)
    val cwd = WorkingDirectory("ssh", "/src a")
    s.split(
      dir("file:///before") + mark("A;aid=z") + "user\r\n$ " + mark("B;aid=z") +
        "echo " + mark("P;k=s") + "abc" + mark("B") + "\r\n" +
        dir("file://ssh/src%20a") + mark("C;aid=z;cmdline_url=discard") +
        "\u001b[31m中文\u001b[m\r\n" + mark("D;23;aid=z") + dir(
          "file:///after"
        ) + prompt
    )
    val first = s.page(0).marks.head
    assertEquals(first.kind, Kind.Prompt)
    assertEquals(first.command.exitCode, Some(23))
    assertEquals(first.command.directory, Some(cwd))
    assertEquals(
      s.page(1).marks.map(m => (m.kind, m.col)),
      List((Kind.Input, 2)),
    )
    assertEquals(s.page(2).marks.head.kind, Kind.Output)
    assertEquals(s.page(3).marks.last.kind, Kind.End)
    assertEquals(s.shell.directory.map(_.path), Some("/after"))
    assertEquals(s.last, Some("中文"))
    assertEquals(s.atOutput(1, 3), None)
    assertEquals(s.atOutput(2, 1), Some("中文"))
    assertEquals(s.atOutput(3, 0), None)
    assertEquals(s.page.selection(0, 79), "user\n$ echo abc\n中文\n$ ")
    assertEquals(s.drain(), "")
  }

  test(
    "Fish-style prompt redraw, execution metadata and post-command cleanup"
  ) {
    val s = new Screen(20, 5, 10)
    val left =
      mark("A;click_events=1") + "> " + mark("B") + "\u001b[K\r\u001b[2C"
    s.split(
      left + "echo ok\r\n" + mark("C;cmdline_url=echo%20ok") +
        "\u001b]0;echo ok\u0007\rok\r\n" + done + "\u001b[?25h\u001b[2m⏎\u001b[m" +
        (" " * 19) + "\r⏎ \r\u001b[K" + left
    )
    assertEquals(s.last, Some("ok"))
    assertEquals(s.page(0).marks.map(_.kind), List(Kind.Input, Kind.Prompt))
    assertEquals(s.takeTitle(), Some("echo ok"))
    assertEquals(s.takeBell(), false)
  }

  test(
    "same-line outputs have exclusive ends, including at the pending right margin"
  ) {
    val s = new Screen(20, 3, 10)
    s.write(
      prompt + "a" + start + "one" + done + prompt + "b" + start + "two" + done + prompt
    )
    assertEquals(s.last, Some("two"))
    assertEquals(s.atOutput(0, 2), None)
    assertEquals(s.atOutput(0, 3), Some("one"))
    assertEquals(s.atOutput(0, 6), None)
    assertEquals(s.atOutput(0, 9), Some("two"))
    assertEquals(s.atOutput(0, 12), None)
    s.write("\r\n" + start + "x" * 18 + "中" + done)
    assert(s.page.wrapPending)
    assertEquals(s.last, Some("x" * 18 + "中"))
    s.write("z")
    assertEquals(s.last, Some("x" * 18 + "中"))
  }

  test(
    "prompt navigation uses the viewport, skips secondary prompts and filters failed commands"
  ) {
    val s = new Screen(18, 3, 100)
    s.write(
      command(1, 1) + command(2) + command(3, 127) + command(4) + command(
        5
      ) + prompt
    )
    assertEquals(s.page.top, 8L)
    assertEquals(s.jump(), 6L)
    assertEquals(s.jump(failed = true), 4L)
    assertEquals(s.jump(failed = true), 0L)
    assertEquals(s.jump(failed = true), 0L)
    assertEquals(s.jump(next = true), 2L)
    assertEquals(s.jump(next = true), 4L)
    assertEquals(s.jump(next = true), 6L)
    assertEquals(s.jump(next = true), 8L)
    assertEquals(s.jump(next = true), 8L)
    assertEquals(s.last, Some("answer 5"))
  }

  test(
    "an empty, cancelled, mismatched or malformed command cannot become a failure"
  ) {
    val s = new Screen(32, 5, 20)
    s.write(mark("D;13") + command(1) + prompt + "^C" + mark("D;130") + "\r\n")
    assertEquals(s.last, Some("answer 1"))
    assert(s.page(2).marks.head.command.cancelled)
    s.write(
      mark("A;aid=1") + mark("C;aid=1") + "a" + mark("D;2;aid=2") + "b" + mark(
        "D;0;aid=1"
      )
    )
    assertEquals(s.last, Some("ab"))
    s.write(start + done)
    assertEquals(s.last, None)
    for (code <- Seq("", "-1", "256", "1a", "999999999999999999999999")) {
      s.write("\r\n" + prompt + start + "x" + mark("D;" + code))
      assertEquals(s.page.current.marks.head.command.exitCode, None)
    }
    assertEquals(s.jump(failed = true), s.page.live)
    s.write(start + "implicit" + mark("A"))
    assertEquals(s.last, Some("implicit"))
  }

  test("malformed, cancelled and excessive marks are harmless and bounded") {
    val s = new Screen(16, 2, 2)
    s.split(
      mark("A?") + mark("C\u0000") + mark("P;k=r") + mark("A;k=s") +
        mark("A;" + "q" * 8200) + "\u001b]133;A\u001a" + mark("D;2") + mark("X")
    )
    assert(!s.shell.hasMarks)
    s.write((mark("A") + mark("B") + start + done) * 1000)
    assert(s.page.current.marks.size <= 4)
    assertEquals(s.page.cursor, 0)
    assertEquals(s.drain(), "")
  }

  test("fresh lines and prompt kinds work with nested prompt decorations") {
    val s = new Screen(20, 5, 20)
    s.write(
      "line" + mark("L") + mark("L") + "next" + mark("N") + "x" +
        mark("I") + mark("P;k=r") + mark("B") + mark("A;k=c") + mark("B")
    )
    assertEquals(s.page.y, 2)
    assertEquals(s.page(2).marks.map(_.kind), List(Kind.Input, Kind.Prompt))
    assertEquals(s.page(2).marks.last.col, 0)
  }

  test(
    "a stray D is ignored before input and the first aid identifies the command"
  ) {
    val s = new Screen(20, 4, 10)
    s.write(
      mark("A") + mark("D;1") + "$ " + mark("B;aid=outer") +
        "test\r\n" + mark("C;aid=inner") + "ignored\r\n" + start +
        "a" + mark("D;1;aid=inner") + "b" + mark("D;00023;aid=outer")
    )
    assertEquals(s.last, Some("ab"))
    assertEquals(s.page(0).marks.last.command.exitCode, Some(23))
    s.write(
      "\r\n" + prompt + mark("C;aid=outer") + "a" +
        mark("D;1;aid=inner") + "b" + done
    )
    assertEquals(s.last, Some("ab"))
  }

  test(
    "line clearing preserves live output redraws but discards overwritten boundaries"
  ) {
    val s = new Screen(20, 4, 10)
    s.write(start + "0%\r\u001b[2K100%\r\n" + done + "\u001b[2K" + prompt)
    assertEquals(s.last, Some("100%"))
    s.write("\u001b[H\u001b[Knot the output")
    assertEquals(s.last, None)
    assertEquals(s.atOutput(0, 0), None)
    s.write("\u001b[2J\u001b[H" + start + "old" + done + "\rnew")
    assertEquals(s.last, None)
  }

  test("insertion and deletion move both output boundaries with the text") {
    val s = new Screen(20, 4, 10)
    s.write("in" + start + "abc" + done + "$ \r\u001b[2C\u001b[3@")
    assertEquals(s.last, Some("abc"))
    assertEquals(s.atOutput(0, 4), None)
    assertEquals(s.atOutput(0, 5), Some("abc"))
    s.write("\u001b[2P")
    assertEquals(s.last, Some("abc"))
    assertEquals(s.atOutput(0, 3), Some("abc"))
    assertEquals(s.atOutput(0, 6), None)
  }

  test(
    "output boundaries follow both cells of protected and overwritten wide glyphs"
  ) {
    val s = new Screen(20, 4, 10)
    s.write(start + "\u001b[1\"q中\u001b[0\"q" + done + "\r\u001b[?2K")
    assertEquals(s.last, Some("中"))
    s.write("\u001b[Cx")
    assertEquals(s.last, None)
    s.write("\r\n " + start + "xy" + done + "\r中")
    assertEquals(s.last, None)
  }

  test("the last command is chronological even after a cursor move") {
    val s = new Screen(20, 5, 10)
    s.write(
      "\u001b[4;1H" + start + "old" + done +
        "\u001b[1;10H" + start + "right" + done +
        "\u001b[H" + start + "new" + done
    )
    assertEquals(s.last, Some("new"))
    assertEquals(s.atOutput(0, 2), Some("new"))
    assertEquals(s.atOutput(0, 6), None)
    assertEquals(s.atOutput(0, 10), Some("right"))
    assertEquals(s.atOutput(3, 2), Some("old"))
    s.write("\r\u001b[2K")
    assertEquals(s.last, None)
  }

  test(
    "undoing a provisional wide wrap restores the command at the history limit"
  ) {
    for (limit <- 0 to 1) {
      val s = new Screen(4, 2, limit)
      s.split(start + "top\r\n" + ("mid\r\n" * limit) + "abc⌚︎" + done)
      assertEquals(s.page.first, 0L)
      assertEquals(s.last, Some("top\n" + ("mid\n" * limit) + "abc⌚︎"))
      val first = s.page.line(0).marks.head.command
      assert(!first.clipped)
      if (limit == 0) {
        s.write("\u001b[H\u001b[2Kxyz")
        assertEquals(s.last, None)
      }
    }
  }

  test("dense prompt streams and historical directory retention are bounded") {
    val s = new Screen(100, 2, 320)
    s.write((start + "x" + done) * 90)
    assertEquals(s.page.current.marks.size, 64)
    assertEquals(s.last, Some("x"))
    val prefix = "/" + ("a" * 7400)
    for (i <- 1 to 300)
      s.write("\r\n" + dir(s"file://host$prefix$i") + start + "ok" + done)
    assert(s.page.line(1).marks.head.command.directory.isDefined)
    assertEquals(s.page.current.marks.head.command.directory, None)
    assertEquals(
      s.shell.directory,
      Some(WorkingDirectory("host", prefix + "300")),
    )
    assertEquals(s.last, Some("ok"))
  }

  test(
    "resizing and mixed-width history keep output boundaries attached to graphemes"
  ) {
    val random = new Random(0x13307)
    val text = "中👩🏽‍💻aa⌚︎bb❤️cc🇨🇳\n\nreply é and family 👨‍👩‍👧‍👦"
    for (width <- 3 to 22) {
      val s = new Screen(width, 6, 300)
      s.write(
        prompt + "input" + start + text.replace("\n", "\r\n") + done + prompt
      )
      for (i <- 0 until 60) {
        assertEquals(
          s.last,
          Some(text),
          s"width=$width iteration=$i size=${s.page.cols}x${s.page.rows}",
        )
        s.resize(2 + random.nextInt(30), 2 + random.nextInt(14))
      }
    }
  }

  test(
    "scrollback loss clips an output to retained rows, then removes it entirely"
  ) {
    val s = new Screen(16, 3, 2)
    s.write(
      prompt + "log\r\n" + start + "a\r\nb\r\nc\r\nd\r\ne\r\n" + done + prompt
    )
    assertEquals(s.last, Some("b\nc\nd\ne"))
    assertEquals(s.atOutput(s.page.first, 0), s.last)
    s.page.historyLimit(1)
    assertEquals(s.last, Some("c\nd\ne"))
    s.write("\u001b[3J")
    assertEquals(s.last, Some("d\ne"))
    s.write("\r\n\r\n")
    assertEquals(s.last, Some("e"))
    s.write("\r\n")
    assertEquals(s.last, None)
    s.write("\r\n\r\n\r\n")
    assertEquals(s.last, None)
  }

  test(
    "line insertion, deletion, erasure and recycling cannot capture unrelated text"
  ) {
    val s = new Screen(24, 6, 5)
    s.write(command(1) + prompt)
    s.write("\u001b[1;1H\u001b[L")
    assertEquals(s.atOutput(2, 2), Some("answer 1"))
    s.write("\u001b[M")
    assertEquals(s.atOutput(s.page.live + 1, 2), Some("answer 1"))
    s.write("\u001b[2;1H\u001b[M")
    assertEquals(s.last, None)
    s.write("\u001b[2J")
    assert((0 until s.page.rows).forall(row => s.page(row).marks.isEmpty))
    s.write("unrelated\r\n" * 30)
    assertEquals(s.last, None)
    assertEquals(s.jump(), s.page.live)
  }

  test(
    "alternate screen output is isolated, soft reset retains history, RIS clears all reports"
  ) {
    val s = new Screen(24, 6, 12)
    s.write(dir("file://local/x") + command(1) + prompt + "tui\r\n" + start)
    s.write("\u001b[?1049h" + dir("file://other/y") + command(2, 1))
    assert(s.alternate)
    assert((0 until s.page.rows).forall(row => s.page(row).marks.isEmpty))
    s.resize(17, 5)
    s.write("\u001b[?1049l" + "finished" + done + "\u001b[!p")
    assertEquals(s.last, Some("finished"))
    assertEquals(s.shell.directory.map(_.path), Some("/x"))
    s.write("\u001bc")
    assertEquals(s.shell.directory, None)
    assert(!s.shell.hasMarks)
    assertEquals(s.last, None)
  }
}
