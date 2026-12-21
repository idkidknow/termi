package termi.testing

import Processes.*

private object Rendering {
  private val output = os.pwd / "out" / "rendering"
  private val cellWidth = 10
  private val cellHeight = 23
  private val marker = 0x0c2238
  private val sample = "-> != => === !== <= >= ++ ::"
  private val csi = "\u001b["
  private val reset = csi + "0m"
  // Visually identical pens with different VT attributes force shaping boundaries.
  private val split = sample.zipWithIndex.map { case (char, i) =>
    (if (i % 2 == 1) csi + "38;2;216;222;233m" else reset) + char
  }.mkString + reset
  private val link = "\u001b]8;;https://example.org\u001b\\"
  private val end = "\u001b]8;;\u001b\\"
  private val content = Seq(
    csi + "48;2;12;34;56m " + reset,
    sample,
    split,
    "a->b 12345  x!==y  after",
    "a中->z  e\u0301->Q",
    "Ab6gT",
    (1 to 5).map(i => s"${csi}4:$i;58:2::12:34:56m      $reset").mkString,
    csi + "4:3;58;2;12;34;56m中  ->" + reset,
    csi + "4;38;2;12;34;56;58;5;2;59m      " + reset,
    "-" + link + ">" + end + "  -\u0301>  " + link + "->" + end,
    csi + "1;4;9;44m->" + reset + "  " + csi + "3m=>" + reset,
    "->",
    "->",
    "e\u0301" + csi + "3b" + "+" + csi + "b" + csi + "10b",
    "e\u0301" * 4 + "++",
    "👨‍👩‍👧‍👦  X",
    "    X",
    "❤️🇨🇳👍🏽1️⃣Z",
    "        Z",
  )

  private def page(lines: Seq[String]): String =
    csi + "2J" + lines.zipWithIndex
      .map((line, i) => s"$csi${i + 1};1H$line")
      .mkString

  private def compare(plain: Frame, shaped: Frame, spacing: Int): Unit = {
    val cw = cellWidth + spacing
    def block(frame: Frame, row: Int, col: Int, count: Int) =
      frame.crop(col * cw, row * cellHeight, count * cw, cellHeight)
    assert(
      block(plain, 1, 0, sample.length) == block(plain, 2, 0, sample.length)
    )
    assert(
      block(plain, 2, 0, sample.length) == block(shaped, 2, 0, sample.length)
    )
    for (token <- Seq("->", "!=", "=>", "===", "!==", "<=", ">=")) {
      val start = sample.indexOf(token)
      assert(
        block(plain, 1, start, token.length) != block(
          shaped,
          1,
          start,
          token.length,
        ),
        token,
      )
    }
    for (
      (row, col, length) <- Seq(
        (3, 3, 10),
        (3, 16, 8),
        (4, 5, 4),
        (4, 11, 1),
        (9, 0, 7),
        (12, 0, 2),
      )
    )
      assert(
        block(plain, row, col, length) == block(shaped, row, col, length),
        (row, col),
      )
    assert(block(shaped, 9, 8, 2) == block(shaped, 1, 0, 2), "OSC 8 label")
    assert(block(shaped, 10, 0, 2) != block(plain, 10, 0, 2), "Bold underline")
    assert(block(shaped, 10, 4, 2) != block(plain, 10, 4, 2), "Italic")
    assert(
      block(shaped, 11, 0, 2) != block(shaped, 12, 0, 2),
      "Cursor boundary",
    )

    val wave = Seq(3, 3, 2, 1, 1, 2)
    val patterns =
      Seq(Seq(2), Seq(1, 3), wave, Seq(2, 0), Seq(2, 2, 2, 2, 0, 0))
    for (frame <- Seq(plain, shaped)) {
      for ((pattern, i) <- patterns.zipWithIndex) {
        val left = i * 6 * cw
        for (x <- left until left + 6 * cw) {
          val marked =
            (1 to 4).filter(y => frame(x, 7 * cellHeight - y) == marker)
          val expected =
            if (i == 1) pattern
            else Seq(pattern(x % pattern.length)).filter(_ != 0)
          assert(marked == expected, (i, x, marked, expected))
        }
      }
      assert(block(frame, 8, 0, 6) == block(frame, 6, 0, 6), "SGR 59")
      for (x <- 0 until 6 * cw)
        assert(
          frame(x, 8 * cellHeight - wave(x % 6)) == marker,
          "Wide and ligature underline",
        )
      assert(block(frame, 13, 0, 16) == block(frame, 14, 0, 16), "REP")
      assert(
        block(frame, 15, 2, 6) == block(frame, 16, 2, 6),
        "Family emoji crossed a cell boundary",
      )
      assert(
        block(frame, 17, 8, 4) == block(frame, 18, 8, 4),
        "Emoji width or fallback ink",
      )
    }
  }

  private def compareFira(normal: Frame, spaced: Frame): Unit = {
    val (w, h) = normal.cellSize()
    assert(spaced.cellSize() == (w + 2, h))
    for (token <- Seq("->", "=>")) {
      val start = sample.indexOf(token)
      val arrow = normal.crop(start * w, h, 2 * w, h)
      assert(
        arrow != normal.crop(start * w, 2 * h, 2 * w, h),
        s"Missing Fira Code $token",
      )
      val background = normal.crop(0, h, 1, h)
      for (x <- Seq(w - 1, w))
        assert(
          normal.crop(start * w + x, h, 1, h) != background,
          s"Gap in $token",
        )
      assert(
        arrow == spaced.crop(start * (w + 2) + 2, h, 2 * w, h),
        s"Broken Fira Code $token",
      )
    }
    for (col <- Seq(0, 3, 5, 6, 7, 8, 9))
      assert(
        normal.crop(col * w, 3 * h, w, h) == spaced
          .crop(col * (w + 2) + 1, 3 * h, w, h),
        col,
      )
  }

  def run(): Unit = {
    os.makeDir.all(output)
    Sway.isolated(testFonts = true) { sway =>
      temporary { work =>
        Seat.withDevice(sway) { device =>
          sway.persistentKeyboard {
            device.move(500, 400)
            val test = new Rendering(sway, work, device)
            test.animation()
            for (spacing <- Seq(0, 2))
              compare(
                test.exercise(false, spacing),
                test.exercise(true, spacing),
                spacing,
              )
            compareFira(
              test.exercise(true, 0, "Fira Code"),
              test.exercise(true, 2, "Fira Code"),
            )
          }
        }
      }
    }
    println(
      "Ligatures, grid alignment, selection, cursor, underlines and run eviction passed"
    )
  }
}

private final class Rendering(sway: Sway, work: os.Path, device: Seat) {
  import Rendering.*
  import sway.*

  private def frame(): Frame = {
    val data = screenshot()
    assert(data.width == Sway.width && data.height == Sway.height)
    data
  }

  private def cell(row: Int, col: Int) =
    frame().crop(col * cellWidth, row * cellHeight, cellWidth, cellHeight)

  private def drag(row: Int, width: Int, expected: String): Unit = {
    def move(x: Int) = device.move(x, row * cellHeight + cellHeight / 2)
    move(1)
    device.press()
    move(width * cellWidth - 1)
    device.release()
    await(s"copy $expected")(paste() == expected)
    if (expected == "-") {
      val separate = cell(2, 1)
      await("ligature split at selection edge")(cell(1, 1) == separate)
    }
    move(6 * cellWidth)
    device.click()
  }

  private def animation(): Unit = {
    val dir = work / "animation"
    val config = dir / "config.toml"
    os.write(
      config,
      """font.family = "JetBrains Mono"
font.size = 16
font.line_spacing = 1
font.ligatures = true
window.padding_x = 0
window.padding_y = 0
window.opacity = 0.75
colors.cursor = "#ff0077"
colors.cursor_text = "#112233"
cursor.animation.enabled = true
cursor.animation.duration_ms = 1000
""",
      createFolders = true,
    )
    val pink = 0xff0077
    val w = cellWidth
    val h = cellHeight
    val hide = csi + "?25l"
    val show = csi + "?25h"
    val home = csi + "H"
    RawTerminal(sway, dir, Some(config)) { exchange =>
      await("animation GPU frame")(seen(dir / "stderr", "first-swap"))
      // Repeat the same cell so two static frames supply the exact expected
      // pixels for any split of a glyph, including antialiasing and opacity.
      exchange(hide + page(Seq.fill(6)(csi + "4;9m" + "H" * 6 + reset)) + home)
      val plain = waitForFrame("ordinary glyphs")(f =>
        f(0, 0) != pink && f(0, h / 2) != f(0, 0)
      )
      exchange(show)
      val origin = waitForFrame("static block")(_(0, 0) == pink)
      def slide(horizontal: Boolean): Unit = {
        val dest = if (horizontal) "1;6" else "6;1"
        val step = if (horizontal) w else h
        assert(exchange(csi + dest + "H" + csi + "6n") == csi + dest + "R")
        def edge(f: Frame) = (0 until 6 * step).indexWhere(i =>
          (if (horizontal) f(i, 0) else f(0, i)) == pink
        )
        val mid = waitForFrame("block across two glyphs") { f =>
          val a = edge(f)
          a > 0 && a < 4 * step && a % step >= step / 3 && a % step <= 2 * step / 3 &&
          (horizontal || origin(0, a % h - 1) == pink)
        }
        val offset = edge(mid)
        for (y <- 0 until 6 * h; x <- 0 until 6 * w) {
          val covered =
            if (horizontal) y < h && x >= offset && x < offset + w
            else x < w && y >= offset && y < offset + h
          val expected = if (covered) origin(x % w, y % h) else plain(x, y)
          assert(
            mid(x, y) == expected,
            (horizontal, x, y, offset, mid(x, y), expected),
          )
        }
        val end =
          waitForFrame("block reaches destination")(f => edge(f) == 5 * step)
        exchange(hide)
        waitForFrame("cursor hidden")(_.pixels == plain.pixels)
        exchange(show)
        waitForFrame("same frame after static redraw")(_.pixels == end.pixels)
        exchange(hide + home)
        waitForFrame("reset while hidden")(_.pixels == plain.pixels)
        exchange(show)
        waitForFrame("stationary start")(_.pixels == origin.pixels)
      }
      slide(horizontal = true)
      slide(horizontal = false)
      exchange(csi + "6 q")
      waitForFrame("beam shape")(f => f(0, 0) == pink && f(2, 0) != pink)
      exchange(csi + "50G")
      waitForFrame("moving beam")(f => (80 to 400).exists(x => f(x, 0) == pink))
      exchange(hide)
      waitForFrame("cancel beam in flight")(_.pixels == plain.pixels)
      exchange(csi + "4 q" + show)
      waitForFrame("resume as underline from the last visible position")(f =>
        (80 until 48 * w).exists(x => f(x, h - 1) == pink)
      )
      waitForFrame("underline at target")(_(49 * w, h - 1) == pink)
      exchange(home)
      waitForFrame("moving underline")(f =>
        (80 to 400).exists(x => f(x, h - 1) == pink)
      )
      exchange(csi + "?1049h" + csi + "3;3H")
      waitForFrame("slide on screen switch")(f =>
        (h until 3 * h - 1).exists(y =>
          (2 * w until 50 * w).exists(x => f(x, y) == pink)
        )
      )
      waitForFrame("underline on alternate screen")(_(2 * w, 3 * h - 1) == pink)
      exchange(
        csi + "?1049l" + page(
          Seq("中" + "x->e\u0301👩‍💻" * 7)
        ) + csi + "2 q" + csi + "1;2H"
      )
      waitForFrame("block covers both halves of a wide glyph")(f =>
        f(0, 0) == pink && f(2 * w - 1, 0) == pink && f(2 * w, 0) != pink
      )
      device.move(3 * w, h / 2)
      device.press()
      device.move(40 * w, h / 2)
      device.release()
      val selected =
        waitForFrame("selection across shaped runs")(_(3 * w, 0) == 0x394e68)
      exchange(csi + "46G")
      val crossing = waitForFrame("wide block sliding over selection")(f =>
        (8 * w until 33 * w).exists(x => f(x, 0) == pink)
      )
      assert((0 until 46 * w).count(x => crossing(x, 0) == pink) == 2 * w)
      assert(crossing(4 * w, 0) == selected(4 * w, 0))
      waitForFrame("narrow block after arrival")(f =>
        f(45 * w, 0) == pink && f(46 * w, 0) != pink
      )
      exchange("\r\n")
      waitForFrame("slide back across the line on CRLF")(f =>
        (10 * w until 35 * w).exists(x => f(x, h) == pink)
      )
      waitForFrame("block at next line")(_(0, h) == pink)
      device.ime("p", active = true)
      waitForFrame("preedit at logical position")(_(0, h) == 0x30445e)
      exchange(csi + "8;3H")
      waitForFrame("preedit tracks the new position while the cursor moves")(
        f =>
          f(2 * w, 7 * h) == 0x30445e &&
            (3 * h until 6 * h).exists(y =>
              (0 until 3 * w).exists(x => f(x, y) == pink)
            )
      )
    }
  }

  private def interactive(initial: Frame): Unit = {
    drag(1, 1, "-")
    drag(1, 2, "->")
    drag(5, 2, "Ab")
    drag(15, 2, "👨‍👩‍👧‍👦")
    drag(17, 8, "❤️🇨🇳👍🏽1️⃣")
    val steady = cell(12, 1)
    command("blink")
    await("blink-off phase")(cell(12, 1) != steady)
    await("blink-on phase")(cell(12, 1) == steady)
    command("steady")
    for (_ <- 0 until 6) {
      Thread.sleep(80)
      assert(cell(12, 1) == steady, "Steady cursor blinked")
    }

    def batch(name: String, content: String): Unit = {
      os.write.over(work / name, content)
      command(name)
      await("input during sync")(os.exists(work / (name + ".done")))
    }
    def mark(red: Int) = s"${csi}48;2;$red;34;56m $reset"
    def red = frame()(0, 0) >> 16
    val hold = csi + "?2026h"
    val release = csi + "?2026l"
    batch("hold", hold + page(Seq(mark(70))))
    Thread.sleep(80)
    assert(frame().pixels == initial.pixels, "Partial update escaped")
    batch("again", release + hold + page(Seq(mark(71))))
    await("completed sync frame", timeoutMs = 700)(red == 70)
    batch("release", release)
    await("released sync frame", timeoutMs = 700)(red == 71)
    batch("timeout", hold + page(Seq(mark(72))))
    Thread.sleep(80)
    assert(red == 71)
    await("silent sync timeout", timeoutMs = 2000)(red == 72)

    for (n <- 0 until 4) {
      val lines = (200 * n until 200 * n + 180 by 10).map(j =>
        (j until j + 10).map(i => f"$i%03d->x").mkString(" ")
      )
      os.write.over(work / "more", page(mark(30 + n) +: lines))
      command("more")
      await("new text frame")(red == 30 + n)
    }
    command("initial")
    await("original glyphs after eviction")(frame().pixels == initial.pixels)
    keys("-M", "ctrl", "-k", "equal", "-m", "ctrl")
    await("glyphs after zoom")(frame().pixels != initial.pixels)
    keys("-M", "ctrl", "-k", "0", "-m", "ctrl")
    await("original glyphs after zoom reset")(frame().pixels == initial.pixels)
  }

  private def exercise(
      enabled: Boolean,
      spacing: Int,
      family: String = "JetBrains Mono",
  ): Frame = {
    val fira = family == "Fira Code"
    val config = work / "test.toml"
    // A late resize must repair the viewport without any further PTY output.
    val oversized =
      if (!enabled && spacing == 0) "window.columns = 380\nwindow.rows = 170\n"
      else ""
    os.write.over(
      config,
      s"""font.family = "$family"
font.size = ${if (fira) 19 else 16}
font.line_spacing = 1
font.letter_spacing = $spacing
font.ligatures = $enabled
cursor.animation.enabled = $enabled
cursor.shape = "beam"
cursor.blink_interval_ms = 200
mouse.copy_on_select = true
window.padding_x = 0
window.padding_y = 0
$oversized""",
    )
    val lines = if (fira) content.take(15) else content
    os.write.over(work / "initial", page(lines) + csi + "13;2H")
    val log = work / "timings"
    val args =
      Seq("--timings", "-c", config.toString, "-e", probe.toString, "render")
    terminalProcess(work, args, log) { term =>
      await("rendering window", timeoutMs = 15000)(
        seen(log, "first-swap") && frame()(0, 0) == marker
      )
      val initial = waitForFrame("initial beam at row 13, column 2") { f =>
        val (w, h) = f.cellSize()
        f(w, 12 * h) == 0xc6d5e9 && f(w, 12 * h - 1) != 0xc6d5e9
      }
      if (!fira) {
        for (y <- 0 until cellHeight; x <- 0 until cellWidth + spacing)
          assert(initial(x, y) == marker, "Scaled first frame")
      }
      val prefix = if (fira) "fira" else "ligatures"
      val tag = if (enabled) "on" else "off"
      sway.run("grim", (output / s"$prefix-$tag-$spacing.png").toString)
      if (enabled && spacing == 0 && !fira) interactive(initial)
      command("q")
      finish(term)
      initial
    }
  }
}
