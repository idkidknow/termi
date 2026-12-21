package termi.vt

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Random

class StreamSuite extends VtSuite {
  private val esc = "\u001b"
  private val csi = esc + "["

  private def checkGrid(s: Screen, clue: String): Unit = {
    val p = s.page
    if (
      p.x < 0 || p.x >= p.cols || p.y < 0 || p.y >= p.rows ||
      p.history < 0 || p.history > 20 || p.top < p.first || p.top > p.live ||
      (s.alternate && p.history != 0)
    ) fail(s"invalid bounds: $clue")
    var y = p.first
    while (y < p.end) {
      val line = p.line(y)
      if (y >= p.live && line.columns != p.cols) fail(s"bad row width: $clue")
      if (line.marks.exists(m => m.col < 0 || m.col > line.columns))
        fail(s"shell mark outside row $y: $clue")
      var x = 0
      while (x < line.columns) {
        val cell = line(x)
        if (
          cell.trailing != (line(x - 1).width == 2) ||
          (cell.width == 2 && !line(x + 1).trailing) ||
          cell.combining.size >= Grapheme.limit ||
          (cell.code >= 0xd800 && cell.code <= 0xdfff)
        )
          fail(s"broken cell $x,$y: $clue")
        x += 1
      }
      y += 1
    }
  }

  // Link identities are local to a screen.
  private def compare(a: Screen, b: Screen, clue: String): Unit = {
    def metadata(s: Screen) = {
      val p = s.page
      (
        p.cols,
        p.rows,
        p.x,
        p.y,
        p.wrapPending,
        p.top,
        p.first,
        p.end,
        s.alternate,
        s.shape,
        s.visible,
        s.reverseVideo,
        p.keyboard.flags,
        p.pointer.current,
        s.reports.mouseFormat,
        s.alternateScroll,
        s.takeTitle(),
        s.takeBell(),
        s.takeClipboardWrite().map(_.toVector),
      )
    }
    assertEquals(metadata(a), metadata(b), clue)
    assertEquals(a.shell.directory, b.shell.directory, clue)
    assertEquals(a.shell.hasMarks, b.shell.hasMarks, clue)
    assertEquals(a.shell.lastOutput, b.shell.lastOutput, clue)
    assert(a.display.colors.sameAs(b.display.colors), clue)
    assertEquals(a.drainBytes().toVector, b.drainBytes().toVector, clue)
    val p = a.page
    def marks(row: Line) = row.marks.map { m =>
      val c = m.command
      (m.kind, m.col, c.phase, c.directory, c.exitCode, c.cancelled, c.clipped)
    }
    var row = p.first
    while (row < p.end) {
      val x = p.line(row)
      val y = b.page.line(row)
      assertEquals(marks(x), marks(y), clue)
      if (
        x.columns != y.columns || x.padding != y.padding || x.continued != y.continued
      )
        fail(s"row $row differs: $clue")
      var col = 0
      while (col < x.columns) {
        val left = x(col)
        val right = y(col)
        if (
          left != right && (left.copy(link = None) != right.copy(link = None) ||
            left.link.map(l => (l.id, l.uri)) != right.link
              .map(l => (l.id, l.uri)))
        )
          fail(s"cell $col,$row differs: $left vs $right: $clue")
        col += 1
      }
      row += 1
    }
  }

  private def feed(s: Screen, data: Array[Byte], random: Random): Unit = {
    var i = 0
    while (i < data.length) {
      val n = (1 + random.nextInt(19)).min(data.length - i)
      s.feed(data.slice(i, i + n), n)
      i += n
    }
  }

  test("every two-part split agrees for UTF-8, OSC, DCS, CSI and replies") {
    val data = ("a中é👨‍👩‍👧‍👦\u001b[4:3;58:5:3m❤️🇨🇳" +
      "\u001b]8;id=1;https://example.org/中\u001b\\link\u001b]8;;\u0007" +
      "\u001b]52;c;5Lit\u001b\\\u001bP+q4d73;436F\u001b\\\u001b]52;c;?\u0007" +
      "\u001b[?1007l\u001b[?1016h\u001b]22;>grab,wait\u0007\u001b]22;?__current__\u001b\\" +
      "\u001b]4;15;#abc;15;?\u0007\u001b]10;red;rgb:1/2/f;?\u001b\\\u001b]111\u0007" +
      "\u001b]7;file://host/tmp/路径%20+%23\u001b\\\u001b]133;A\u0007$ \u001b]133;B\u001b\\" +
      "cmd\r\n\u001b]133;C;cmdline_url=cmd\u0007文👩‍💻\u001b]133;D;42\u001b\\" +
      "\u001bP$qm\u001b\\\u001b[>3u\u001b[?u\u001b[6n\u001b]2;✨\u0007")
      .getBytes(UTF_8)
    for (i <- 0 to data.length) {
      val a = new Screen(9, 4, 20)
      val b = new Screen(9, 4, 20)
      a.focus(true)
      b.focus(true)
      a.feed(data, data.length)
      b.feed(data, i)
      b.feed(data.drop(i), data.length - i)
      compare(a, b, s"split $i")
    }
  }

  test(
    "seeded streaming, cursor edits, scroll margins, Unicode and both screens"
  ) {
    val ops = Vector(
      "👩🏽‍💻",
      "⌚︎",
      "❤️",
      "汉",
      "🇨🇳",
      "🇨",
      "🇳",
      "a",
      "bc",
      "1️⃣",
      "é",
      "가",
      "\u200d",
      "\ufe0f",
      "\ufe0e",
      "\u0308",
      "\n",
      "\r",
      "\b",
      "\t",
      "\u0007",
      esc + "M",
      esc + "7",
      esc + "8",
      esc + "]2;标题\u0007",
      esc + "P$qm" + esc + "\\",
      esc + "P+q5463;4d73" + esc + "\\",
      esc + "]52;;aGk=\u0007",
      esc + "]52;c;?\u0007",
      esc + "]4;2;?;6;?\u0007",
      esc + "]4;2;#135;6;red\u0007",
      esc + "]104;2;6\u0007",
      esc + "]10;#123456;rgb:a/b/c;?\u0007",
      esc + "]110\u0007",
      esc + "]111\u0007",
      esc + "]7;file://host/%E4%B8%AD+文" + esc + "\\",
      esc + "]133;A;click_events=1\u0007",
      esc + "]133;B\u0007",
      esc + "]133;C" + esc + "\\",
      esc + "]133;D;3\u0007",
      esc + "]133;P;k=s\u0007",
      esc + "]133;N\u0007",
      esc + "]10;?;?;?" + esc + "\\",
      esc + "]8;;https://example.org/\u0007",
      esc + "]8;;\u0007",
    ) ++
      Vector(
        "@",
        "X",
        "P",
        "3S",
        "T",
        "r",
        "L",
        "2M",
        "2;5r",
        "3;7s",
        "?69h",
        "?69l",
        "1'}",
        "1'~",
        "2J",
        "3J",
        "K",
        "?0K",
        "4h",
        "4l",
        "?6h",
        "?6l",
        "?7l",
        "?7h",
        "?1049h",
        "?1049l",
        "?2027h",
        "?2027l",
        "?2027$p",
        "?2048h",
        "?2048l",
        "?2048$p",
        "?996n",
        "14t",
        "16t",
        "4:3;58:5:22m",
        "0m",
        "6n",
        "?u",
        ">7u",
        "<u",
        "4b",
        "9999999999D",
        "1\"q",
        "0\"q",
        "1;99H",
        "!p",
      ).map(csi + _)
    for (seed <- 0 until 24) {
      val random = new Random(0x7e1700 + seed)
      val chunks = new Random(seed)
      val a = new Screen(10, 4, 20)
      val b = new Screen(10, 4, 20)
      a.focus(true)
      b.focus(true)
      for (round <- 0 until 30) {
        val label = s"seed=$seed round=$round"
        val w = 2 + random.nextInt(14)
        val h = 1 + random.nextInt(7)
        a.resize(w, h, 8 + round % 3, 16)
        b.resize(w, h, 8 + round % 3, 16)
        val data = Vector
          .fill(50)(ops(random.nextInt(ops.length)))
          .mkString
          .getBytes(UTF_8)
        try {
          a.feed(data, data.length)
          feed(b, data, chunks)
        } catch {
          case e: Exception => fail(s"feeding $label ($w x $h)", e)
        }
        checkGrid(a, label)
        compare(a, b, label)
      }
      a.write(csi + "?1049l")
      b.write(csi + "?1049l")
      compare(a, b, s"main after seed $seed")
    }
  }

  test(
    "invalid bytes, 8192-byte decoder boundaries and EOF are independent of chunking"
  ) {
    for (seed <- 0 until 12) {
      val random = new Random(seed)
      val noise = new Array[Byte](12000)
      random.nextBytes(noise)
      val data = (("a" * (8191 - seed) + "👩‍💻").getBytes(UTF_8) ++ noise ++
        "\u0018\u001b[6nOK".getBytes(UTF_8) ++ Array(0xf0.toByte, 0x9f.toByte))
      val a = new Screen(37, 7, 20)
      val b = new Screen(37, 7, 20)
      a.feed(data, data.length)
      feed(b, data, random)
      a.finishInput()
      b.finishInput()
      checkGrid(a, s"noise $seed")
      compare(a, b, s"noise $seed")
    }
    val s = new Screen(8, 2, 0)
    s.feed(Array(0xf0.toByte, 0x9f.toByte), 2)
    assertEquals(s.page.x, 0)
    s.finishInput()
    assertEquals(s.page.selection(0, 7), "�")
  }

  test("a long OSC title cannot end with an unpaired surrogate") {
    val s = new Screen(10, 2, 0)
    val prefix = "a" * 1023
    s.split(esc + "]2;" + prefix + "🙂\u0007")
    assertEquals(s.takeTitle(), Some(prefix))
    s.write("abc" + csi + "1:2D!")
    assertEquals(s.page.selection(0, 3), "abc!")
  }
}
