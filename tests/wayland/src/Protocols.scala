package termi.testing

import java.util.{Base64, HexFormat}
import Processes.*

final class Protocols(sway: Sway, work: os.Path, device: Seat) {
  import sway.*

  def colors(): Unit = {
    val dir = work / "dynamic-colors"
    val config = dir / "colors.toml"
    val base = "window.padding_x = 0\nwindow.padding_y = 0\n"
    os.write(config, base, createFolders = true)
    RawTerminal(sway, dir, Some(config)) { exchange =>
      val size = exchange("\u001b[16t")
      assert(size.startsWith("\u001b[6;") && size.endsWith("t"), size)
      val cw = size.dropRight(1).split(";").last.toInt
      def samples(): Seq[Int] = {
        val frame = screenshot()
        (0 until 5).map(i => frame(cw * i, 0))
      }

      // The child draws once so subsequent changes must recolor existing cells.
      assert(
        exchange(
          "\u001b[?2031h\u001b[41m \u001b[48;2;18;52;86m \u001b[0;7m \u001b[0m"
        ).isEmpty
      )
      val before = Seq(0xe86b71, 0x123456, 0xd8dee9, 0xc6d5e9, 0x15191f)
      val after = Seq(0xff0000, 0x123456, 0xaabbcc, 0x778899, 0x112233)
      await("initial table")(samples() == before)
      val reply = exchange(
        "\u001b[?2026h\u001b]4;1;red\u0007\u001b]10;#abc;rgb:1/2/3;#778899\u001b\\\u001b]11;?\u0007\u001b[?996n"
      )
      assert(reply == "\u001b]11;rgb:1111/2222/3333\u0007\u001b[?997;1n", reply)
      assert(samples() == before, "Partial synchronized color update")
      assert(exchange("\u001b[?2026l").isEmpty)
      await("OSC recoloring of existing text")(samples() == after)
      os.write.over(
        config,
        base + """window.title = "color-reload"
colors.background = "#ffffff"
colors.foreground = "#332211"
colors.normal.red = "#abcdef"
colors.cursor = "#667788"
""",
      )
      await("new theme")(current().exists(_("name").str == "color-reload"))
      assert(
        exchange(
          "\u001b]11;?\u001b\\"
        ) == "\u001b[?997;2n\u001b]11;rgb:1111/2222/3333\u001b\\"
      )
      assert(samples() == after, "Reload discarded an application override")
      assert(
        exchange(
          "\u001b]104;1\u0007\u001b]110\u0007\u001b]111\u001b\\\u001b]112\u0007"
        ).isEmpty
      )
      val restored = Seq(0xabcdef, 0x123456, 0x332211, 0x667788, 0xffffff)
      await("OSC reset to latest configuration")(samples() == restored)
    }
    println("Dynamic colors, synchronized frames, overrides and resets passed")
  }

  def mouse(): Unit = {
    val dir = work / "mouse-protocols"
    val config = dir / "input.toml"
    os.write(
      config,
      "window.padding_x = 7\nwindow.padding_y = 9\nmouse.alternate_scroll = false\n",
      createFolders = true,
    )
    RawTerminal(sway, dir, Some(config)) { exchange =>
      assert(exchange("\u001b[?1049h\u001b[?1007$p") == "\u001b[?1007;2$y")
      device.move(111, 83)
      device.wheel(1)
      assert(exchange("\u001b[?1007h").isEmpty)
      device.wheel(-1)
      assert(exchange("\u001b[?1h") == "\u001b[A")
      device.wheel(1)
      assert(exchange("\u001b[?1007l\u001b[?1002;1016h") == "\u001bOB")
      device.press()
      device.move(113, 83)
      device.release()
      device.wheel(1)
      val got = exchange("\u001b[?1002;1016l\u001b[?1049l")
      assert(
        got == "\u001b[<0;105;75M\u001b[<32;107;75M\u001b[<0;107;75m\u001b[<65;107;75M",
        got,
      )
      assert(
        exchange(
          "\u001b]22;ew-resize\u0007\u001b]22;?__current__\u0007"
        ) == "\u001b]22;ew-resize\u001b\\"
      )
    }
    println("SGR-Pixels, alternate wheel override and OSC 22 passed")
  }

  def shell(): Unit = {
    val dir = work / "shell-marks"
    val config = dir / "input.toml"
    val settings =
      "window.padding_x = 0\nwindow.padding_y = 0\nclipboard.osc52_write = false\n"
    os.write(config, settings, createFolders = true)
    def copied(value: String): Unit =
      await("shell clipboard contents")(paste() == value)
    def mark(body: String) = s"\u001b]133;$body\u001b\\"
    def jump(key: String, n: Int): Unit = {
      hotkey(key)
      val color = ((100 + n) << 16) | 0x172d
      waitForFrame(s"jump to prompt $n")(_(0, 0) == color)
    }
    def cell(size: String): (Int, Int) = {
      val Array(_, h, w) = size.dropRight(1).split(";")
      (w.toInt, h.toInt)
    }
    def triple(size: String, row: Int, shift: Boolean = false): Unit = {
      val (cw, ch) = cell(size)
      device.move(cw * 2 + 1, ch * row + 2)
      device.control(shift) {
        for (_ <- 0 until 3) device.click()
      }
    }

    copy("unchanged")
    RawTerminal(sway, dir, Some(config)) { exchange =>
      hotkey("d")
      hotkey("o")
      hotkey("Up")
      assert(exchange("\u001b[?25l") == "\u001b[1;6A")
      copied("unchanged")
      val size = exchange("\u001b[16t")
      val rows = Sway.height / cell(size)._2
      val long = "输出 " + "a" * 125 + "👩‍💻\n\n" + (0 until rows + 3)
        .map(i => s"line $i")
        .mkString("\n")
      val outputs = Seq("first", "second 中文", "third", long)
      val text = new StringBuilder(
        "\u001b]7;file://remote.example/src%20dir/%E4%B8%AD+%25\u0007"
      )
      for ((value, i) <- outputs.zipWithIndex) {
        text
          .append(mark("A;click_events=1"))
          .append(s"\u001b[48;2;${100 + i};23;45m \u001b[m$$ ")
          .append(mark("B"))
        text.append(s"run $i\r\n").append(mark(s"C;cmdline_url=run%20$i"))
        text
          .append(value.replace("\n", "\r\n"))
          .append("\r\n")
          .append(mark(if (i % 2 == 0) "D;1" else "D;0"))
      }
      text.append(mark("A")).append("$ ").append(mark("B")).append("\u001b[K")
      assert(exchange(text.result()).isEmpty)
      copied("unchanged")
      hotkey("d")
      copied("/src dir/中+%")
      hotkey("o")
      copied(long)
      jump("Up", 3)
      jump("Home", 2)
      jump("Home", 0)
      jump("Down", 1)

      assert(exchange("\u001b[?1000h\u001b[?1006h").isEmpty)
      triple(size, 1, shift = true)
      assert(exchange("\u001b[?1000l\u001b[?1006l").isEmpty)
      copied(long)
      hotkey("c")
      copied(outputs(1))
      hotkey("o")
      copied(long)
      hotkey("c")
      copied(outputs(1))
      triple(size, 0)
      hotkey("c")
      copied(" $ run 1")
      jump("Down", 2)
      jump("Down", 3)
      hotkey("Down")
      waitForFrame("return to live output")(_(0, 0) != 0x67172d)
      assert(exchange("\u001b[?1049h").isEmpty)
      hotkey("Up")
      hotkey("o")
      assert(
        exchange(
          "\u001b]7;file:///other\u0007\u001b[?1049l"
        ) == "\u001b[1;6A\u000f"
      )
      copied(" $ run 1")

      os.write.over(
        config,
        settings + """keybindings.copy_working_directory = "F9"
keybindings.copy_last_output = "F10"
mouse.copy_on_select = true
colors.background = "#002244"
""",
      )
      waitForFrame("live shell shortcuts")(_(879, 459) == 0x002244)
      keys("-k", "F9")
      copied("/src dir/中+%")
      keys("-M", "ctrl", "-k", "equal", "-m", "ctrl")
      await("zoom before copying older rows")(exchange("\u001b[16t") != size)
      val zoomed = exchange("\u001b[16t")
      jump("Up", 3)
      triple(zoomed, 2)
      copied(long)
      keys("-k", "F9")
      copied("/src dir/中+%")
      keys("-k", "F10")
      copied(long)
      assert(exchange(mark("C") + mark("D;0")).isEmpty)
      keys("-k", "F10")
      assert(exchange("\u001b[?25l").isEmpty)
      copied(long)
      val log =
        (0 until 2000).map(i => f"$i%04d " + "abcdef" * 8).mkString("\n")
      assert(
        exchange(
          "\r\n" + mark("C") + log.replace("\n", "\r\n") + mark("D;0")
        ).isEmpty
      )
      keys("-k", "F10")
      copied(log)
      assert(exchange("\u001bc").isEmpty)
      hotkey("Up")
      assert(exchange("\u001b[?25l") == "\u001b[1;6A")
    }
    println(
      "OSC 7, OSC 133, prompt and failure jumps, command output selection and copy passed"
    )
  }

  def clipboard(): Unit = {
    val dir = work / "osc52"
    os.makeDir(dir)
    val config = dir / "clipboard.toml"
    val initial = "local clipboard"
    for (enabled <- Seq(true, false)) {
      copy(initial)
      os.write.over(
        config,
        if (enabled) "" else "[clipboard]\nosc52_write = false\n",
      )
      RawTerminal(sway, dir, Some(config), capabilities = true) { exchange =>
        val values = os.read.lines(dir / "caps").map { line =>
          val Array(name, value) = line.split("=", 2)
          HexFormat.of().formatHex(name.getBytes("UTF-8")) -> value
        }
        val query = values.map(_._1).mkString(";")
        val expected = values.map { case (key, value) =>
          val found = enabled || key != "4d73"
          val payload = if (found && value.nonEmpty) "=" + value else ""
          s"\u001bP${if (found) 1 else 0}+r${key.toUpperCase(java.util.Locale.ROOT)}$payload\u001b\\"
        }.mkString
        val actual = exchange(s"\u001bP+q$query\u001b\\")
        assert(actual == expected, (actual, expected))
        assert(exchange("\u001b]52;c;?\u0007\u001b]52;;?\u001b\\").isEmpty)
        assert(paste() == initial)
        val text = "远程复制 👋\n" * 20000
        val encoded = Base64.getEncoder.encodeToString(text.getBytes("UTF-8"))
        assert(exchange(s"\u001b]52;c;$encoded\u0007").isEmpty)
        val wanted = if (enabled) text else initial
        await("large OSC 52 write")(paste() == wanted)
        assert(
          exchange(
            "\u001b]52;c;?\u0007\u001b]52;p;YQ==\u0007\u001b]52;c;not-valid\u0007"
          ).isEmpty
        )
        assert(paste() == wanted)
        if (enabled) {
          assert(exchange("\u001b[?1004h").isEmpty)
          run("swaymsg", "workspace number 2")
          await("lost clipboard focus")(!window("focused").bool)
          assert(exchange("\u001b]52;c;YQ==\u0007") == "\u001b[O")
          run("swaymsg", "workspace number 1")
          await("regained clipboard focus")(window("focused").bool)
          assert(exchange("\u001b[?1004l") == "\u001b[I")
          assert(paste() == wanted)
          assert(exchange("\u001b]52;;Yg==\u001b\\").isEmpty)
          await("empty clipboard selector")(paste() == "b")
        }
      }
    }
    println(
      "XTGETTCAP, terminfo, OSC 52 writes, denied reads, focus and opt-out passed"
    )
  }

  def keyboard(): Unit = {
    val dir = work / "kitty-keyboard"
    os.makeDir(dir)
    terminalProcess(
      dir,
      Seq("-c", "/dev/null", "-e", probe.toString, "keyboard"),
      dir / "keyboard.log",
    ) { term =>
      await("Kitty keyboard negotiation")(
        os.exists(dir / "negotiated") && current().nonEmpty
      )
      assert(os.read(dir / "negotiated") == "\u001b[?3u\u001b[0n")
      keys(
        "-M",
        "ctrl",
        "-k",
        "i",
        "-m",
        "ctrl",
        "-k",
        "Tab",
        "-k",
        "Escape",
        "-P",
        "Up",
        "-s",
        "900",
        "-p",
        "Up",
        "-k",
        "Return",
      )
      await("Kitty keyboard report all keys")(os.exists(dir / "enhanced"))
      val data = os.read(dir / "events")
      val begin =
        "\u001b[105;5u\u001b[105;5:3u\t\u001b[27u\u001b[27;1:3u\u001b[A"
      val end = "\u001b[1;1:3A\r"
      assert(data.startsWith(begin) && data.endsWith(end), data)
      val repeats = data.drop(begin.length).dropRight(end.length)
      assert(
        repeats.nonEmpty && repeats.replace("\u001b[1;1:2A", "").isEmpty,
        data,
      )
      assert(os.read(dir / "enhanced") == "\u001b[?27u\u001b[0n")
      keys("-k", "a", "-k", "Return")
      await("Kitty keyboard restore")(os.exists(dir / "restored"))
      assert(
        os.read(
          dir / "text-events"
        ) == "\u001b[97;;97u\u001b[97;1:3u\u001b[13u\u001b[13;1:3u"
      )
      assert(os.read(dir / "restored") == "\u001b[?0u\u001b[0n")
      keys("-M", "ctrl", "-k", "i", "-m", "ctrl")
      finish(term)
      assert(os.read(dir / "legacy") == "\t")
    }
    println(
      "Kitty keyboard negotiation, Ctrl+I, Tab, Escape, repeat, release, text and restore passed"
    )
  }
}
