package termi.testing

import Processes.*

final class Selection(sway: Sway, work: os.Path, device: Seat) {
  import sway.*
  import device.{click, press, release}

  private def copied(text: String): Unit =
    await(s"clipboard text ${text.take(40)}")(paste() == text)

  def mouse(cw: Int, ch: Int): Unit = {
    val y = 9 + ch
    def move(col: Int, dx: Int = 2, line: Int = 0): Unit =
      device.move(17 + col * cw + dx, y + line * ch + 3)

    def selected(line: Int = 0): Seq[Int] = {
      val frame = screenshot()
      (0 until 14).filter(col =>
        frame(17 + col * cw, y + line * ch) == 0x394e68
      )
    }

    copy("unchanged")
    move(6)
    click()
    hotkey("c")
    assert(selected().isEmpty, "Single click selected a cell")
    copied("unchanged")

    move(0)
    press()
    move(0, 3)
    assert(selected().isEmpty, "Pointer jitter selected a cell")
    val before = (cw - 1) / 2
    val after = cw / 2 + 1
    move(3, before)
    await("selection to the left of the midpoint")(selected() == Seq(0, 1, 2))
    move(3, after)
    await("visible drag before release")(selected() == Seq(0, 1, 2, 3))
    copied("unchanged")
    release()
    copied("copy")
    move(0)
    click()
    await("clear selection")(selected().isEmpty)
    hotkey("c")
    copied("copy")

    move(12, cw - 2)
    press()
    move(9, after)
    await("reverse drag before midpoint")(selected() == Seq(10, 11, 12))
    move(9, before)
    release()
    copied("here")

    // Different cells can map to the same text boundary.
    move(1, cw - 2)
    press()
    move(3, before)
    await("anchor in right half")(selected() == Seq(2))
    move(2, before)
    await("drag back to anchor")(selected().isEmpty)
    release()
    copied("here")

    move(3, before)
    press()
    move(3, after)
    release()
    copied("y")

    move(0, 2, 1)
    press()
    move(1, cw - 1, 1)
    await("left half of wide glyph")(selected(1) == Seq(0))
    move(2, 1, 1)
    await("whole wide glyph")(selected(1) == Seq(0, 1, 2))
    release()
    copied("a中")
    move(3, cw - 2, 1)
    press()
    move(2, 1, 1)
    await("right half of wide glyph")(selected(1) == Seq(3))
    move(1, cw - 1, 1)
    release()
    copied("中b")

    move(11, cw - 2)
    press()
    move(1, cw - 1, 1)
    release()
    copied("e\na")

    move(0)
    click()
    click()
    copied("copyword")
    click()
    copied("copyword here")
    move(9)
    click()
    await("single click after line selection")(selected().isEmpty)
    copied("copyword here")
    println(
      "Click to clear, midpoint selection, reverse drag, wide glyphs, rows and multi-click passed"
    )
  }

  def scroll(): Unit = {
    val config = work / "scroll.toml"
    os.write(config, "[mouse]\ncopy_on_select = true\n")
    val log = work / "scroll-log"
    terminalProcess(
      work,
      Seq("-c", config.toString, "--timings", "-e", probe.toString, "scroll"),
      log,
    ) { term =>
      await("scrollback window")(seen(log, "first-swap"))
      keys("-k", "Return")
      val dimensions = work / "scroll-size"
      await("scrollback dimensions")(seen(dimensions, "\n"))
      val Array(rows, cols) = os.read(dimensions).trim.split(" ").map(_.toInt)
      val lines = Array.tabulate(46)(i => f"row$i%02d 中文")
      assert(lines.length > 2 * rows)
      lines(4) += "x" * 130 + " end"
      lines(6) = "x" * (cols - 1) + "中文"
      val expected = lines.mkString("\n")
      os.write(work / "rows", expected)
      keys("-k", "Return")
      await("scrollback contents")(os.exists(work / "rows-ready"))

      def dragAll(from: (Int, Int), to: (Int, Int)): Unit = {
        copy("before drag")
        device.move(from._1, from._2)
        press()
        device.move(to._1, to._2)
        await(s"every row selected at $to", intervalMs = 100) {
          hotkey("c")
          paste() == expected
        }
        copy("before release")
        release()
        copied(expected)
      }

      val top = (1, 1)
      val bottom = (870, 459)
      dragAll(bottom, top)
      dragAll(top, bottom)
      device.move(870, 459)
      press()
      device.move(1, 1)
      Thread.sleep(300)
      device.move(1, 210)
      hotkey("c")
      val paused = paste()
      assert(paused.nonEmpty && paused != expected && expected.endsWith(paused))
      Thread.sleep(250)
      hotkey("c")
      assert(paste() == paused, "Scrolling continued away from the edge")
      device.move(1, 1)
      Thread.sleep(180)
      release()
      await("selection to resume")(paste() != paused)
      Thread.sleep(100)
      val still = screenshot().pixels
      Thread.sleep(200)
      assert(screenshot().pixels == still, "Scrolling continued after release")

      keys("-M", "ctrl", "-k", "equal", "-m", "ctrl")
      keys("-M", "shift", "-k", "End", "-m", "shift")
      dragAll(bottom, top)
      keys("-k", "Return")
      finish(term)
      println(
        "Bidirectional drag autoscroll, history, wrapped text, pause and release passed"
      )
    }
  }

  def hyperlinks(): Unit = {
    val opened = work / "opened"
    os.symlink(work / "xdg-open", probe)
    val environment = env ++ Map(
      "PATH" -> (work.toString + ":" + env("PATH")),
      "OPENED" -> opened.toString,
    )
    val plain = "https://example.test/a(b)?one=1&two=2#p"
    val explicit = "data:text/plain;charset=UTF-8,中文?a=1&b=2;v=3"
    val mail = "mailto:me+tag@example.test?subject=a%20b&body=hi"
    val file = "file:///tmp/中文%20example.txt"
    val adjacent = "https://adjacent.test/"
    os.write(
      work / "links",
      "\u001b[?25l\u001b[2J\u001b[H\u001b[48;2;77;12;155m \u001b[0m\n" +
        s"See ($plain).\n" +
        s"\u001b]8;id=hello;$explicit\u001b\\中文 label\u001b]8;;\u001b\\\n" +
        s"$explicit\n" +
        s"$mail\n\u001b]8;;$file\u0007local file\u001b]8;;\u0007\n" +
        s"URL:$adjacent\u001b]8;;$file\u0007B\u001b]8;;\u0007",
    )
    def launches(urls: String*): Unit =
      await(s"xdg-open arguments $urls")(
        os.read.lines(opened) == urls.map("1 " + _)
      )

    val config = work / "links.toml"
    for (enabled <- Seq(true, false)) {
      os.write.over(opened, "")
      def configure(prefixes: String = ""): Unit = os.write.over(
        config,
        s"""window.padding_x = 0
window.padding_y = 0
mouse.open_links = $enabled
mouse.copy_on_select = true
colors.foreground = "#6afed2"
$prefixes
""",
      )
      configure()
      val log = work / "links-log"
      val args = Seq(
        "-c",
        config.toString,
        "--timings",
        "-e",
        probe.toString,
        "links",
        enabled.toString,
      )
      terminalProcess(work, args, log, environment) { term =>
        await("hyperlink window")(
          seen(log, "first-swap") && screenshot()(0, 0) == 0x4d0c9b
        )
        val (cw, ch) = screenshot().cellSize()
        def move(col: Int, row: Int): Unit =
          device.move(col * cw + 2, row * ch + 4)
        def underlined(col: Int, row: Int): Boolean = {
          val frame = screenshot()
          val y = (row + 1) * ch - 2 * math.max(1, ch / 16)
          (0 until cw).forall(x => frame(col * cw + x, y) == 0x6afed2)
        }
        def controlClick(
            drag: Boolean = false,
            shift: Boolean = false,
            replace: Boolean = false,
        ): Unit =
          device.control(shift) {
            if (shift) await("Shift overrides mouse capture")(underlined(5, 1))
            press()
            if (drag) move(4, 2)
            if (replace) {
              os.write(work / "replace-link", "")
              await("link replacement")(screenshot()(0, 0) == 0x630c9b)
            }
            release()
          }

        move(8, 1)
        if (enabled) {
          await("plain URL hover underline")(underlined(5, 1))
          assert(!underlined(4, 1) && !underlined(5 + plain.length, 1))
          click()
          assert(os.read(opened).isEmpty)
          controlClick()
          launches(plain)
          move(1, 2)
          await("OSC 8 wide label")(underlined(5, 2))
          assert(!underlined(5, 1))
          val right = (Sway.width / cw - 1) * cw
          val bottom = (Sway.height / ch - 1) * ch
          waitForFrame("OSC 8 preview")(_(right, bottom) == 0x394e68)
          controlClick()
          launches(plain, explicit)
          move(0, 2)
          controlClick(drag = true)
          copied("中文")
          move(1, 3)
          controlClick()
          waitForFrame("no preview over the same URI in plain text")(
            _(right, bottom) != 0x394e68
          )
          assert(!underlined(1, 3))
          configure("mouse.link_prefixes = ['DaTa:text/plain']")
          await("reloaded prefix under stationary pointer")(underlined(1, 3))
          controlClick()
          launches(plain, explicit, explicit)
          configure("mouse.link_prefixes = []")
          await("automatic links disabled")(!underlined(1, 3))
          move(1, 5)
          waitForFrame("OSC 8 file preview")(_(right, bottom) == 0x394e68)
          controlClick()
          launches(plain, explicit, explicit, file)
          move(1, 4)
          controlClick()
          assert(!underlined(1, 4))
          configure()
          await("default mailto prefix restored")(underlined(1, 4))
          controlClick()
          launches(plain, explicit, explicit, file, mail)
          // No hover wait between motion, click and leaving the line.
          device.control() {
            move(6, 6)
            click()
            move(1, 2)
          }
          launches(plain, explicit, explicit, file, mail, adjacent)
          move(6, 6)
          await("plain link next to OSC 8")(underlined(4, 6))
          assert(!underlined(4 + adjacent.length, 6))
          move(1, 2)
          await("hover after selection")(underlined(5, 2))
          // Change the target between press and release, keeping the label intact.
          controlClick(replace = true)
          keys("-k", "Return")
          await("URL erased by PTY overwrite")(!underlined(5, 2))
          controlClick()
        } else {
          for (row <- Seq(1, 2, 4, 5)) {
            move(5, row)
            controlClick()
            assert(!underlined(5, row))
          }
          keys("-k", "Return")
        }
        val expected =
          if (enabled)
            Seq(plain, explicit, explicit, file, mail, adjacent).map("1 " + _)
          else Seq.empty
        assert(os.read.lines(opened) == expected)
        keys("-k", "Return")
        if (enabled) {
          await("terminal mouse capture")(screenshot()(0, 4 * ch) == 0x4d0c9b)
          move(8, 1)
          controlClick()
          assert(!underlined(5, 1) && os.read.lines(opened) == expected)
          controlClick(shift = true)
          launches(plain, explicit, explicit, file, mail, adjacent, plain)
          keys("-k", "Return")
        }
        finish(term)
        if (enabled)
          assert(
            os.read(work / "link-reports") == "\u001b[<16;9;2M\u001b[<16;9;2m"
          )
      }
    }
    println(
      "Plain URI and OSC 8 hover, preview, Ctrl+click argv, drag, overwrite and opt-out passed"
    )
  }
}
