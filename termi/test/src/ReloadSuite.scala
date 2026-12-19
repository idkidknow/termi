package termi.vt

import termi.config.{Options, WindowMode}

class ReloadSuite extends VtSuite {
  private lazy val defaults = Options.defaults
  private def light =
    defaults.copy(colors = defaults.colors.copy(background = 0xffffff))

  test(
    "a live reload retains launch settings and compares palette values by content"
  ) {
    val a = defaults.copy(timings = true)
    val b = defaults.copy(
      shell = defaults.shell.copy(program = Some("unrelated")),
      env = Map("TERM" -> "other"),
      window = defaults.window.copy(
        mode = WindowMode.Fullscreen,
        appId = "other",
        columns = 123,
        rows = 99,
      ),
      keyboard = defaults.keyboard.copy(ime = !defaults.keyboard.ime),
      colors = defaults.colors.copy(palette = defaults.colors.palette.clone()),
    )
    assertEquals(a.updated(b), a)
    val c =
      a.updated(b.copy(font = b.font.copy(size = 17), colors = light.colors))
    assertEquals(c.font.size, 17)
    assertEquals(c.colors.background, 0xffffff)
    assertEquals(c.shell, a.shell)
  }

  test(
    "2031 reports user palette changes only, 996 always reports the configured theme"
  ) {
    val s = new Screen(20, 4, 0)
    val query = "\u001b[?2031$p"
    val on = "\u001b[?2031h"
    s.split(query + on + on + query)
    assertEquals(s.drain(), "\u001b[?2031;2$y\u001b[?2031;1$y")
    s.configure(light, true)
    s.configure(light, true)
    s.configure(
      light.copy(colors = light.colors.copy(selection = 0xaaaaaa)),
      true,
    )
    assertEquals(s.drain(), "\u001b[?997;2n")
    s.write("\u001b[?996n\u001b]11;?\u0007")
    assertEquals(
      s.drain(),
      "\u001b[?997;2n\u001b]11;rgb:ffff/ffff/ffff\u0007",
    )
    val p = light.colors.palette.clone()
    p(1) = 0xff00
    s.configure(light.copy(colors = light.colors.copy(palette = p)), true)
    assertEquals(s.palette(1), 0xff00)
    assertEquals(s.drain(), "\u001b[?997;2n")
    for (off <- List("\u001b[?2031l", "\u001b[!p", "\u001bc")) {
      s.split(on + off + query)
      s.configure(defaults, true)
      s.configure(light, true)
      assertEquals(s.drain(), "\u001b[?2031;2$y")
    }
  }

  test(
    "reload preserves explicit cursor and scroll modes, including saved defaults"
  ) {
    val s = new Screen(10, 3, 5)
    s.write("\u001b7\u001b[2 q\u001b[?1007h")
    val next = light.copy(
      cursor = defaults.cursor.copy(shape = CursorShape.Beam, blink = true),
      mouse = defaults.mouse.copy(alternateScroll = false),
    )
    s.configure(next, true)
    assertEquals(s.shape, CursorShape.Block)
    assert(!s.blink && s.alternateScroll)
    s.write("\u001b8")
    assertEquals(s.shape, CursorShape.Beam)
    assert(s.blink)
    s.split("\u001b[?12l\u001b[?1049h\u001b[4 q")
    s.configure(
      next.copy(cursor = next.cursor.copy(shape = CursorShape.Underline)),
      true,
    )
    s.split("\u001b[?1049l")
    assertEquals(s.shape, CursorShape.Underline)
    assert(!s.blink)
    s.write("\u001b[!p")
    assert(!s.alternateScroll && s.blink)
  }

  test("smaller history trims oldest rows and clamps the scroll position") {
    val s = new Screen(10, 3, 5)
    s.write((0 to 7).mkString("\r\n"))
    s.page.scroll(5)
    val cursor = s.page.cursor
    val live = s.page.live
    s.configure(
      defaults.copy(scrolling = defaults.scrolling.copy(history = 2)),
      true,
    )
    assertEquals(s.page.history, 2)
    assertEquals(s.page.cursor, cursor)
    assertEquals(s.page.live, live)
    assertEquals(s.page.visible(0)(0).code, '3'.toInt)
    s.configure(defaults, true)
    s.write("\r\n8\r\n9\r\n10")
    assertEquals(s.page.history, 5)
    s.write("\u001b[?1049h\u001b[?1049l")
    assert(s.page.atBottom)
  }

  test("a clipboard opt-out discards in-flight OSC 52 without changing focus") {
    val s = new Screen(10, 3, 5)
    s.focus(true)
    s.write("\u001b]52;c;YQ==\u0007\u001b]52;c;Y")
    s.configure(defaults.copy(osc52Write = false), true)
    s.configure(defaults, true)
    s.write("g==\u0007")
    assertEquals(s.takeClipboardWrite(), None)
    s.write("\u001b]52;c;Yw==\u0007")
    assertEquals(s.takeClipboardWrite().map(_.toList), Some(List(99.toByte)))
    s.configure(defaults, false)
    s.write("\u001bP+q4D73\u001b\\")
    assertEquals(s.drain(), "\u001bP0+r4D73\u001b\\")
  }
}
