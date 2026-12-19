package termi.vt

import termi.config.Options

class ScreenSuite extends VtSuite {
  test(
    "Fish's alternate-screen probe and DECSC restore the configured cursor"
  ) {
    val s = new Screen(12, 4, 5000, CursorShape.Beam)
    assert(s.visible && s.cursorVisible && s.page.cursor == 0)
    assertEquals(s.shape, CursorShape.Beam)
    s.write("\u001b[?1049h\u001b[?1049l")
    assertEquals(s.shape, CursorShape.Beam)
    s.write("\u001b7\u001b[2 q")
    assertEquals(s.shape, CursorShape.Block)
    s.write("\u001b8")
    assertEquals(s.shape, CursorShape.Beam)
    s.write("a中\u0007\u001b[?25l\u001b[?1049h\u001b[4 q\u001b[Halt")
    assertEquals(s.shape, CursorShape.Underline)
    assert(s.takeBell() && !s.takeBell() && !s.visible)
    assert(s.alternate && s.cell(0).code == 'a')
    s.write("\u001b[?1049l\u001b[?25h")
    assertEquals(s.shape, CursorShape.Beam)
    assert(!s.alternate && s.cell(1).code == '中' && s.visible)
    s.write("\u001b[2 q\u001b[0 q")
    assertEquals(s.shape, CursorShape.Beam)
  }

  test("byte-wise UTF-8, wide glyphs, combining marks and midpoint selection") {
    val s = new Screen(12, 4, 10)
    s.split("a中é")
    assertEquals(s.page.cursor, 4)
    assert(s.cell(1).code == '中' && s.cell(1).width == 2 && s.cell(2).trailing)
    assert(s.cell(3).code == 'e' && s.cell(3).combining == Vector(0x301))
    assertEquals(s.page.selection(0, 3), "a中é")
    assertEquals(s.page.selection(2, 2), "中")
    val expected = List(
      (0.49, false, 0),
      (0.50, false, 0),
      (0.50, true, 1),
      (0.51, false, 1),
      (1.99, true, 1),
      (2.00, false, 1),
      (2.00, true, 3),
      (2.01, false, 3),
      (3.49, false, 3),
      (3.51, false, 4),
      (12.1, false, 12),
    )
    expected.foreach { (column, backward, edge) =>
      assertEquals(s.page.edge(0, column, backward), edge.toLong)
    }
    assertEquals(s.page.edge(1, -0.1, true), 12L)
    assertEquals(s.page.wordAt(2), (0L, 3L))
  }

  test("SGR tracks palette, true colour and font attributes independently") {
    val palette = Array.fill(16)(0)
    palette(1) = 0x336699
    val colors = Options.defaults.colors.copy(palette = palette)
    val s = new Screen(12, 4, 10, colors = colors)
    val style = s.cell(0).style
    assertEquals(style.bg, Color.Default)
    assertEquals(style.bg.resolve(colors.background, s.palette), 0x15191f)
    assertEquals(style.fg.resolve(colors.foreground, s.palette), 0xd8dee9)
    assertEquals(s.palette(1), 0x336699)
    s.write("a中é\u001b[1;3;4;9;38;2;11;22;33;48;5;125m!\u001b[0m.")
    val pen = s.cell(4).style
    assert(
      pen.bold && pen.italic && pen.underline == Underline.Single && pen.strike
    )
    assertEquals(pen.fg, Color.Rgb(0x0b1621))
    assertEquals(pen.bg, Color.Indexed(125))
    assertEquals(s.cell(5).style, Style.default)
    s.write("\u001b[38:2::255:127:0mR\u001b[48;5;999mB")
    assertEquals(s.cell(6).style.fg, Color.Rgb(0xff7f00))
    assertEquals(s.cell(7).style.bg, Color.Default)
  }

  test(
    "split title reports once, cursor and input mode replies preserve order"
  ) {
    val s = new Screen(12, 4, 10)
    s.write("a中é!\u001b[6n")
    assertEquals(s.drain(), "\u001b[1;6R")
    s.write("\u001b]2;te")
    assertEquals(s.takeTitle(), None)
    s.write("rmi\u0007")
    assertEquals(s.takeTitle(), Some("termi"))
    assertEquals(s.takeTitle(), None)
    s.write("\u001b[?2004h")
    s.reports.text("x\ry", paste = true)
    assertEquals(s.drain(), "\u001b[200~x\ry\u001b[201~")
    s.write("\u001b[?1h")
    assertEquals(s.reports.cursor('A'), "\u001bOA")
    s.write("\u001b[?1000h\u001b[?1006h")
    assert(s.mouseReporting)
    s.reports.mouseMove(2, 5, 0)
    s.reports.mouseButton(1, true, 0)
    s.reports.mouseButton(1, false, 0)
    assertEquals(s.drain(), "\u001b[<0;6;3M\u001b[<0;6;3m")
    s.write("\u001b[?1000l\u001b[?1004h")
    s.reports.focus(true)
    s.reports.focus(false)
    assertEquals(s.drain(), "\u001b[I\u001b[O")
  }

  test("interrupted writes retain the suffix and append subsequent replies") {
    val s = new Screen(12, 4, 10)
    s.output.send("a" * 1024)
    var block = false
    assert(!s.output.flush { (_, _, _) =>
      if (block) 0 else { block = true; 1000 }
    })
    s.output.send("b" * 1000)
    s.write("\u001b[6n")
    assertEquals(s.drain(), "a" * 24 + "b" * 1000 + "\u001b[1;1R")
    assertEquals(s.drain(), "")
  }

  test("bounded history, viewport anchoring, resizing and erase-saved-lines") {
    val limit = 5000
    val s = new Screen(12, 4, limit)
    val page = s.page
    s.write("\u001b[2J\u001b[Ha\r\nb\r\nc\r\nd\r\ne")
    assert(page.history == 1 && s.cell(0).code == 'b')
    assert(page.scroll(1) && s.cell(0).code == 'a')
    s.write("\r\nf")
    assert(s.cell(0).code == 'a')
    page.scroll(-100)
    s.resize(18, 6)
    assert(s.cell(0).code == 'a')
    s.write("\r\nwide中" * (limit + 10))
    assertEquals(page.history, limit)
    page.scroll(limit + 10)
    assertEquals(page.top, page.first)
    (2 until 40).foreach(i => s.resize(i, i / 2))
    s.write("\u001b[3J")
    assert(page.history == 0 && page.atBottom)
  }

  test(
    "history eviction preserves absolute selection coordinates and soft wraps"
  ) {
    val s = new Screen(4, 3, 5)
    val p = s.page
    s.write("abcdEFG\r\nHi\r\nJ\r\nK\r\n")
    assert(p.top == 3 && p.first == 0)
    assert(!p.line(0).continued && p.line(1).continued && !p.line(2).continued)
    assertEquals(p.selection(0, 19), "abcdEFG\nHi\nJ\nK")
    assertEquals(p.edge(3, 0.51, false), 13L)
    assert(p.scroll(20) && p.top == 0)
    assert(!p.scroll(1) && p.line(4)(0).code == 'K')
    s.write("L\r\nM\r\nN\r\n")
    assert(p.top == 1 && p.first == 1)
    assert(!p.contains(0) && p.edge(0, 3.0, false) == 4)
    assert(p.line(1).continued && s.cell(0).code == 'E')
    val generation = s.generation
    s.write("\u001b[?1049h")
    assert(
      generation != s.generation && !s.page.scroll(1) && s.page.line(1)(0).blank
    )
    s.write("\u001b[?1049l")
    assert(s.page.line(1)(0).code == 'E')
    val before = s.generation
    s.write("\u001b[3J")
    assert(before != s.generation && p.first == p.top)
  }

  test("one-row windows and short scrollback limits") {
    (0 to 3).foreach { limit =>
      val s = new Screen(8, 1, limit)
      s.write("line\r\n")
      assert(s.page.history == 0 && !s.page.scroll(1))
      s.resize(8, 2)
      s.write("line\r\n" * 8)
      s.page.scroll(5000)
      assert(s.page.history == limit && s.page.top == s.page.first)
      assertEquals(s.cursorVisible, limit == 0)
      s.resize(8, 5)
    }
  }
}
