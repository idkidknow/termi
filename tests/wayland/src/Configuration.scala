package termi.testing

import java.nio.file.Files
import scala.util.Using
import Processes.*

final class Configuration(sway: Sway, work: os.Path, device: Seat) {
  import sway.*

  def configured(selection: Selection): Unit = {
    val home = work / "settings"
    val environment =
      env ++ Map("XDG_CONFIG_HOME" -> home.toString, "HOME" -> work.toString)
    val config = home / "termi" / "config.toml"
    val project = work / "src"
    os.makeDir(project)
    os.symlink(work / "probe", probe)
    val path = ujson.write(work.toString + ":" + env("PATH"))
    os.write(
      config,
      s"""[shell]
program = "probe"
args = ["configured", "one two", "中文"]
working_directory = "~/src"
[env]
PATH = $path
TERM = "xterm"
TEST_VALUE = "from config"
[window]
title = "测试窗口"
dynamic_title = false
app_id = "termi-custom"
mode = "fullscreen"
columns = 78
rows = 24
padding_x = 17
padding_y = 9
[font]
size = 18
letter_spacing = 2
line_spacing = 3
[colors]
background = "#153454"
normal.red = "#0aee57"
bright.green = "#f45186"
cursor = "#fc00ff"
[cursor]
shape = "beam"
unfocused_shape = "beam"
[keyboard]
ime = false
repeat = false
alt_sends_escape = false
[clipboard]
osc52_write = false
[mouse]
copy_on_select = true
[keybindings]
toggle_fullscreen = ["F9", "Super+F8"]
""",
      createFolders = true,
    )
    val log = work / "settings-log"
    def custom = current("termi-custom").get
    def grid(name: String) =
      os.read(project / name).trim.split(" ").map(_.toInt).toList
    terminalProcess(work, Seq("--timings"), log, environment) { term =>
      await("configured window")(
        seen(log, "first-swap") && os.exists(project / "initial")
      )
      assert(
        os.read.lines(project / "state") == Seq(
          project.toString,
          "one two",
          "中文",
          "xterm",
          "from config",
        )
      )
      assert(custom("name").str == "测试窗口" && custom("fullscreen_mode").num == 1)
      val rgb = waitForFrame("configured palette")(_(17, 9) == 0x0aee57)
      assert(rgb(16, 9) == 0x153454 && rgb(17, 8) == 0x153454)
      val (cw, ch) = rgb.cellSize(17, 9)
      assert(rgb(17 + cw, 9) == 0xf45186 && rgb(17 + 2 * cw, 9) == 0x153454)
      assert(
        rgb(17, 9 + 3 * ch) == 0xfc00ff && rgb(
          17 + cw / 2,
          9 + 3 * ch,
        ) == 0x153454
      )
      val measured = Seq((Sway.height - 2 * 9) / ch, (Sway.width - 2 * 17) / cw)
      // Before the first map, Sway can advertise zero dimensions.
      assert(Seq(Seq(24, 78), measured).contains(grid("initial")))
      keys("-k", "F9")
      await("custom shortcut")(custom("fullscreen_mode").num == 0)
      keys("-M", "logo", "-k", "F8", "-m", "logo")
      await("Super shortcut")(custom("fullscreen_mode").num == 1)
      keys("-k", "F9")
      keys("-k", "F11")
      assert(custom("fullscreen_mode").num == 0)
      selection.mouse(cw, ch)
      keys("-M", "alt", "-k", "y", "-m", "alt")
      using(
        start(
          "wtype",
          "-s",
          "100",
          "-P",
          "x",
          "-s",
          "850",
          "-p",
          "x",
          "-k",
          "Return",
        )
      ) { keyboard =>
        Thread.sleep(300)
        device.ime("p", active = false)
        finish(keyboard)
      }
      finish(term, code = 31)
      assert(grid("size") == measured)
      assert(os.read(project / "line") == "\u001b[23~yx")
    }

    call(
      Seq(terminal.toString, "-e", probe.toString, "override"),
      work,
      environment,
    )
    assert(os.read(project / "override") == "from config")
    os.write.over(config, "font.size = 0\n")
    val result = call(Seq(terminal.toString, "-e", "true"), work, environment)
    assert(
      result.err.text().contains("font.size") && result.err
        .text()
        .contains("defaults")
    )
    println(
      "Configured shell, cwd, environment, colors, cursor, keybindings, IME, repeat, CLI override and fallback passed"
    )
  }

  def translucent(): Unit = {
    val config = work / "transparent.toml"
    os.write(
      config,
      """window.opacity = 0.5
window.padding_x = 0
window.padding_y = 0
colors.background = "#ff0080"
colors.normal.red = "#ff0080"
colors.cursor = "#00ed00"
cursor.shape = "beam"
cursor.unfocused_shape = "hidden"
cursor.animation.enabled = true
cursor.blink = true
cursor.blink_interval_ms = 160
""",
    )
    val log = work / "transparency-log"
    await("previous window to close")(current("termi-custom").isEmpty)
    val backdrop = screenshot()(200, 10)
    val args = Seq(
      "-c",
      config.toString,
      "--timings",
      "-e",
      probe.toString,
      "transparent",
    )
    terminalProcess(work, args, log) { term =>
      await("translucent window")(seen(log, "first-swap"))
      val rgb = waitForFrame("opaque ANSI background")(_(0, 0) == 0xff0080)
      val background = rgb(200, 10)
      assert(
        background != backdrop && background != 0xff0080,
        (background, backdrop),
      )
      val (cw, ch) = rgb.cellSize()
      assert(rgb(0, ch) == background, "Unfocused cursor visible")
      using(start("wtype", "-s", "1800", "-k", "Return")) { keyboard =>
        for (expected <- Seq(0x00ed00, background, 0x00ed00))
          await("beam blink", timeoutMs = 1000) {
            val frame = screenshot()
            assert(frame(cw / 2, ch) == background, "Beam became a block")
            frame(0, ch) == expected
          }
        finish(keyboard)
      }
      finish(term)
      println(
        "Explicit config, zero padding, transparency, opaque ANSI and cursor blink passed"
      )
    }
  }

  def notices(): Unit = {
    val dir = work / "notices"
    val config = dir / "termi" / "config.toml"
    val log = dir / "stderr"
    val environment =
      Map("XDG_CONFIG_HOME" -> dir.toString, "PATH" -> dir.toString)
    os.write(config, "font.size = 0\n", createFolders = true)
    RawTerminal(sway, dir, None, environment = environment) { exchange =>
      assert(seen(log, "font.size") && seen(log, "defaults"))
      val size = "\u001b[18t"
      val before = exchange("\u001b[41m \u001b[0m\u001b[?25l" + size)
      val frame = waitForFrame("fallback terminal")(_(6, 6) == 0xe86b71)
      val (cw, ch) = frame.cellSize(6, 6)
      val rows = (frame.height - 12) / ch
      val bottom = 6 + (rows - 1) * ch
      val gold = 0xf5c779
      def visible(f: Frame): Boolean = f(6, bottom) == gold
      assert(visible(frame))
      assert(
        (bottom until bottom + ch).exists(y =>
          (6 until 6 + 20 * cw).exists(x => frame(x, y) != gold)
        ),
        "Missing warning text",
      )
      assert(exchange(s"\u001b[$rows;1H\u001b[42m \u001b[0m").isEmpty)
      waitForFrame("notice avoids the cursor")(f =>
        f(6, 6) == gold && f(6, bottom) == 0x8fc88a
      )
      assert(exchange("\u001b[H" + size) == before)
      waitForFrame("notice returns to the bottom")(visible)
      // Repairing a file to the already active defaults must also clear it.
      os.write.over(config, "")
      val clean =
        waitForFrame("repaired startup configuration")(_(6, bottom) == 0x8fc88a)
      os.write.over(config, "cursor.shape = 'bad'\n")
      waitForFrame("live configuration diagnostic")(visible)
      assert(seen(log, "cursor.shape"))
      assert(exchange("\u001b[?1000;1006h").isEmpty)
      device.move(6 + 5 * cw, bottom + ch / 2)
      device.click()
      waitForFrame("click to dismiss")(_.pixels == clean.pixels)
      assert(
        exchange("\u001b[?1000;1006l" + size) == before,
        "Click reached the PTY",
      )

      assert(exchange("\u001b[2;1Hhttps://example.test/").isEmpty)
      device.move(6 + 4 * cw, 6 + ch + ch / 2)
      device.control() { device.click() }
      waitForFrame("missing xdg-open")(visible)
      assert(seen(log, "cannot execute xdg-open"))
      os.write.over(config, "colors.background = '#123456'\n")
      val repaired = waitForFrame("new theme")(_(6, 6 + 5 * ch) == 0x123456)
      assert(visible(repaired), "Reload cleared an unrelated warning")
      device.move(6 + 5 * cw, bottom + ch / 2)
      device.click()
      waitForFrame("dismiss link error")(_(6, bottom) == 0x8fc88a)

      os.symlink(dir / "xdg-open", probe)
      def open(path: String, row: Int): Unit = {
        assert(exchange(s"\u001b[$row;1Hhttps://example.test/$path").isEmpty)
        device.move(6 + 4 * cw, 6 + (row - 1) * ch + ch / 2)
        device.control() { device.click() }
      }
      // Leave one opener running while other children exit out of order.
      open("hold", 3)
      await("long-running opener")(os.exists(dir / "open-started"))
      assert(exchange(size) == before, "Opener blocked the PTY")
      open("ok", 4)
      val pid = dir / "open-ok"
      await("successful opener reaped")(
        os.exists(pid) && !os.exists(os.root / "proc" / os.read(pid))
      )
      assert(!visible(screenshot()), "Successful opener raised a warning")

      open("fail?token=private", 5)
      waitForFrame("xdg-open failed after launch")(visible)
      assert(seen(log, "xdg-open exited with status 4 (operation failed)"))
      assert(!seen(log, "private"), "Leaked URI or opener stderr")
      device.move(6 + 5 * cw, bottom + ch / 2)
      device.click()
      waitForFrame("dismiss exit status")(!visible(_))
      open("signal", 6)
      waitForFrame("opener terminated by a signal")(visible)
      assert(seen(log, "xdg-open exited with status 143"))
      assert(exchange(size) == before)
    }
    // RawTerminal has waited for termi to exit. The opener must still be alive.
    os.write(dir / "release-open", "")
    await("opener outlived terminal")(os.exists(dir / "open-finished"))
    println(
      "Startup, reload and link errors, dismissal and PTY isolation passed"
    )
  }

  def animation(): Unit = {
    val dir = work / "motion-reload"
    val config = dir / "config.toml"
    val base = """window.padding_x = 0
window.padding_y = 0
colors.cursor = "#00ed00"
cursor.blink_interval_ms = 1500
"""
    os.write(config, base, createFolders = true)
    RawTerminal(sway, dir, Some(config)) { exchange =>
      await("GPU before enabling animation")(seen(dir / "stderr", "first-swap"))
      val green = 0x00ed00
      val csi = "\u001b["
      val style = "\u001bP$q q\u001b\\"
      exchange(csi + "41m " + csi + "0m" + csi + "2;1H" + csi + "6 q")
      val initial = waitForFrame("steady beam")(_(0, 0) == 0xe86b71)
      val (cw, ch) = initial.cellSize()
      def reload(title: String, enabled: Boolean, duration: Int): Unit = {
        os.write.over(
          config,
          base + s"""window.title = "$title"
cursor.animation.enabled = $enabled
cursor.animation.duration_ms = $duration
""",
        )
        await(title)(current().exists(_("name").str == title))
      }
      reload("animated", true, 1000)
      assert(exchange(csi + "41G" + style) == "\u001bP1$r6 q\u001b\\")
      def moving(f: Frame) = f(40 * cw, ch) != green &&
        (cw until 40 * cw).exists(x => f(x, ch) == green)
      waitForFrame("enabled by reload")(moving)
      reload("shorter", true, 1)
      assert(moving(screenshot()), "Reload changed an in-flight duration")
      reload("disabled", false, 1000)
      waitForFrame("disable at target")(f =>
        f(40 * cw, ch) == green && f(40 * cw + cw / 2, ch) != green
      )
      exchange(csi + "5 q")
      waitForFrame("beam in off phase")(_(40 * cw, ch) != green)
      reload("blink", true, 60)
      assert(
        screenshot()(40 * cw, ch) != green,
        "Enabling animation reset blinking",
      )
      assert(exchange(style) == "\u001bP1$r5 q\u001b\\")
    }
  }

  def live(): Unit = {
    val dir = work / "reload"
    os.makeDir(dir)
    val config = dir / "config.toml"
    val original =
      "window.padding_x = 0\nwindow.padding_y = 0\ncolors.background = \"#111111\"\n"
    val changed =
      original.replace("111111", "ffffff") + "colors.normal.red = \"#ff0080\"\n"
    val temp = dir / "tmp"
    val query = "\u001b[?996n"
    val light = "\u001b[?997;2n"
    val dark = "\u001b[?997;1n"
    val bg = "\u001b]11;?\u0007"
    val white = "\u001b]11;rgb:ffff/ffff/ffff\u0007"
    val clipboard = "\u001bP+q4D73\u001b\\"
    def incomplete(target: os.Path, exchange: String => String): Unit = {
      Using.resource(Files.newBufferedWriter(target.toNIO)) { writer =>
        Thread.sleep(150)
        assert(
          exchange(query) == light,
          "Applied a truncated file before close",
        )
        writer.write(original)
        writer.flush()
        Thread.sleep(150)
        assert(exchange(query) == light, "Applied an unfinished write")
      }
    }

    os.write(config, original)
    val backdrop = screenshot()(200, 10)
    val log = dir / "stderr"
    RawTerminal(sway, dir, Some(config)) { exchange =>
      assert(
        exchange("\u001b[?2031h\u001b[41m \u001b[0m\u001b[?25l" + query) == dark
      )
      waitForFrame("initial theme")(_(200, 10) == 0x111111)
      val dimensions = "\u001b[16t\u001b[18t"
      val initial = exchange(dimensions)
      keys("-M", "ctrl", "-k", "equal", "-m", "ctrl")
      await("manual zoom")(exchange(dimensions) != initial)
      val zoomed = exchange(dimensions)
      os.write.over(
        config,
        changed + "clipboard.osc52_write = false\nfont.size = -1\n",
      )
      await("failed configuration diagnostic")(seen(log, "font.size"))
      assert(exchange(query + clipboard).startsWith(dark + "\u001bP1+r"))
      assert(screenshot()(200, 10) == 0x111111)

      // Stage both files before starting the debounce interval.
      val intermediate = dir / "intermediate"
      os.write(intermediate, original.replace("111111", "333333"))
      os.write(temp, changed)
      replace(intermediate, config)
      replace(temp, config)
      val opaque =
        waitForFrame("atomic theme replacement")(_(200, 10) == 0xffffff)
      assert(opaque(0, 0) == 0xff0080)
      val applied = exchange(bg + dimensions)
      assert(
        applied == light + white + zoomed,
        (applied, light + white + zoomed),
      )
      os.write.over(config, changed)
      os.write.over(
        config,
        changed + "window.opacity = 0.5\nclipboard.osc52_write = false\n",
      )
      val translucent = waitForFrame("live transparency") { frame =>
        frame(200, 10) != backdrop && frame(200, 10) != 0xffffff
      }
      assert(
        translucent(0, 0) == 0xff0080,
        (translucent(0, 0), translucent(200, 10), backdrop),
      )
      assert(exchange(clipboard) == "\u001bP0+r4D73\u001b\\")
      os.write.over(
        config,
        changed + """font.size = 23
window.title = "reloaded"
clipboard.osc52_write = true
cursor.shape = "beam"
keybindings.toggle_fullscreen = "F9"
shell.program = "unused"
""",
      )
      await("live title")(current().exists(_("name").str == "reloaded"))
      waitForFrame("opaque background")(_(200, 10) == 0xffffff)
      val configured = exchange(dimensions)
      assert(configured != initial && configured != zoomed)
      keys("-M", "ctrl", "-k", "0", "-m", "ctrl")
      assert(exchange(dimensions) == configured)
      assert(exchange(clipboard).startsWith("\u001bP1+r"))
      assert(exchange("\u001bP$q q\u001b\\") == "\u001bP1$r6 q\u001b\\")
      keys("-k", "F9")
      await("reloaded shortcut")(window("fullscreen_mode").num != 0)
      keys("-k", "F9")
      await("fullscreen reset")(window("fullscreen_mode").num == 0)
      assert(exchange("\u001b[?2031l").isEmpty)

      // The previous save's debounce timer can expire during an in-place edit.
      os.write.over(config, changed)
      incomplete(config, exchange)
      await("completed in-place edit")(exchange(query) == dark)
      os.write.over(config, changed)
      assert(os.read(config) == changed)
      await("save followed by a read-only open")(exchange(query) == light)
      os.remove(config)
      incomplete(config, exchange)
      waitForFrame("recreated configuration")(_(200, 10) == 0x111111)
      assert(exchange(query) == dark)
      val cwd = dir / "shell-cwd"
      os.makeDir(cwd)
      val withDir = changed + s"shell.working_directory = \"$cwd\"\n"
      os.write.over(config, withDir)
      await("valid cwd")(exchange(query) == light)
      os.write.over(config, original)
      await("original theme")(exchange(query) == dark)
      os.remove(cwd)
      os.write.over(config, withDir)
      await("revalidated working directory")(seen(log, "no such directory"))
      assert(exchange(query) == dark)
      os.makeDir(cwd)
      os.write.over(config, withDir)
      await("repaired working directory")(exchange(query) == light)
    }

    val home = dir / "config-home"
    val environment = Map("XDG_CONFIG_HOME" -> home.toString)
    val target = home / "termi" / "config.toml"
    os.makeDir(home)
    RawTerminal(sway, dir, None, environment = environment) { exchange =>
      val defaultBackground = exchange(bg)
      val remote = dir / "theme.toml"
      os.makeDir(target / os.up)
      os.write(remote, changed)
      os.symlink(target, remote)
      await("first default configuration")(exchange(bg) == white)
      os.write(temp, original)
      replace(temp, remote)
      await("symlink target replacement")(exchange(query) == dark)
      val second = dir / "another.toml"
      os.write(second, changed)
      os.symlink(temp, second)
      replace(temp, target)
      await("retargeted symlink")(exchange(query) == light)
      os.remove(second)
      incomplete(second, exchange)
      await("new symlink target")(exchange(query) == dark)
      os.write.over(second, "")
      await("closed empty file to restore defaults")(
        exchange(bg) == defaultBackground
      )
    }
    val firstDir = home / "first"
    os.move(target / os.up, firstDir)
    os.symlink(target / os.up, firstDir)
    val next = home / "next"
    os.makeDir(next)
    os.write(next / "config.toml", changed)
    RawTerminal(sway, dir, None, environment = environment) { exchange =>
      assert(exchange(query) == dark)
      os.symlink(temp, next)
      replace(temp, target / os.up)
      await("retargeted configuration directory")(exchange(query) == light)
      os.write.over(next / "config.toml", original)
      await("new directory contents")(exchange(query) == dark)
    }
    println(
      "File events, atomic saves, symlinks, active theme, opacity, font, keys and rollback passed"
    )
  }
}
