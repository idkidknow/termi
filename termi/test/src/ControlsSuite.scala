package termi.vt

class ControlsSuite extends VtSuite {
  test("narrowing one long line keeps only the configured history and cursor") {
    val screen = new Screen(1024, 3, 64)
    val page = screen.page
    val content = "0123456789abcdef" * 4000 + "中文Z"
    screen.write(content)
    screen.resize(2, 2)
    assertEquals(page.history, 64)
    assertEquals(page.cursor, 3)
    assertEquals(
      page.selection(page.first * 2, page.end * 2 - 1),
      content.takeRight(126 + 3),
    )
    assert(page.scroll(Int.MaxValue) && page.top == page.first)
    assert(!page.scroll(Int.MaxValue))
    screen.resize(1024, 3)
    assertEquals(page.history, 0)
    assertEquals(
      page.selection(page.first * 1024, page.end * 1024 - 1).trim,
      content.takeRight(126 + 3),
    )
    assertEquals(page.cursor, 131)
  }

  test("a wide glyph is never split by writes, insert, delete or erase") {
    val screen = new Screen(6, 3, 0)
    screen.write("中a文b\r\u001b[C!\u001b[2G\u001b[P")
    assertEquals(screen.page.selection(0, 5), " a文b")
    screen.write("\u001b[1;4H\u001b[X")
    assertEquals(screen.page.selection(0, 5), " a  b")
    screen.write("\u001b[H中ab文\u001b[3G\u001b[@")
    assertEquals(screen.page.selection(0, 5), "中 ab")
    assert(screen.cell(5).blank && !screen.cell(5).trailing)
  }

  test(
    "region scrolling preserves lines outside the margins and does not create history"
  ) {
    val screen = new Screen(6, 4, 10)
    screen.write("A\r\nB\r\nC\r\nD\u001b[2;3r\u001b[?6h\u001b[2;1H\nX")
    assertEquals(screen.page.selection(0, 23), "A\nC\nX\nD")
    screen.write("\u001b[H\u001bMY\u001b[6n")
    assertEquals(screen.page.selection(0, 23), "A\nY\nC\nD")
    assertEquals(screen.drain(), "\u001b[1;2R")
    assertEquals(screen.page.history, 0)
    screen.write("\u001b[?6l\u001b[r\u001b[4;1H\nZ")
    assertEquals(screen.page.history, 1)
    assertEquals(screen.page.selection(0, 29), "A\nY\nC\nD\nZ")
  }

  test("tabs, DEC graphics and auto wrap toggling survive chunk boundaries") {
    val screen = new Screen(12, 3, 0)
    screen.split("\u001b(0lqqk\u001b(B\tX\u001b[?7l12345")
    assertEquals(screen.page.selection(0, 11), "┌──┐    X125")
    screen.split("\u001b[?7hA文\u001b[2;3H\u001bH\r\tB")
    assertEquals(screen.page.selection(0, 14), "┌──┐    X12A文B")
    screen.write("\u001bc")
    assertEquals(screen.page.cursor, 0)
    assertEquals(screen.page.history, 0)
    assert(screen.cell(0).blank)
    screen.write("\t.")
    assertEquals(screen.cell(8).code, '.'.toInt)
  }

  test("oversized or cancelled sequences do not swallow later text") {
    val screen = new Screen(24, 3, 4)
    screen.write("\u001b[31" + "0" * 2048 + "mA")
    screen.split("\u001b]2;incomplete\u0018B\u001bPignored\u001b\\C")
    screen.write("\u001b]8;;https://x/" + "xyz" * 12000 + "\u001b\\D")
    assertEquals(screen.page.selection(0, 3), "ABCD")
    assertEquals(screen.takeTitle(), None)
    assertEquals(screen.cell(0).style, Style.default)
    assertEquals(screen.link(3), None)
    screen.split("\u001b]2;ok\u001b\\")
    assertEquals(screen.takeTitle(), Some("ok"))
  }

  test(
    "malformed UTF-8 is replaced without hiding a following escape sequence"
  ) {
    val screen = new Screen(12, 2, 0)
    screen.feed(Array(0xe4.toByte, 0xb8.toByte), 2)
    screen.split("\u001b[31m中")
    assertEquals(screen.cell(0).code, 0xfffd)
    assertEquals(screen.cell(1).code, '中'.toInt)
    assertEquals(screen.cell(1).style.fg, Color.Indexed(1))
  }

  test("live links share one budget regardless of the number of cells") {
    val pool = new LinkBudget(350)
    val url = LinkUri.parse("https://example.org/").get
    val first = pool.create(url, None).get
    val second = pool.create(url, None).get
    assertEquals(pool.create(url, None), None)
    assert(!first.sameGroup(second))
    assert(first.sameGroup(first))
  }

  test("colour queries round-trip without leaking SGR subparameters") {
    val screen = new Screen(20, 4, 0)
    screen.split("\u001b[1;4:3;38:2:0:17:34:51;48:5:199mX")
    val expected = Style(
      fg = Color.Rgb(0x112233),
      bg = Color.Indexed(199),
      bold = true,
      underline = Underline.Curly,
    )
    assertEquals(screen.cell(0).style, expected)
    screen.write("\u001bP$qm\u001b\\")
    val reply = screen.drain()
    assertEquals(reply, "\u001bP1$r0;1;4:3;38:2:17:34:51;48:5:199m\u001b\\")
    screen.write(
      "\u001b[0m\u001b[" + reply
        .stripPrefix("\u001bP1$r")
        .stripSuffix("\u001b\\") + "Y"
    )
    assertEquals(screen.cell(1).style, expected)
    screen.write("\u001b[4:0;38:2:12;9mZ")
    assertEquals(
      screen.cell(2).style,
      expected.copy(underline = Underline.Off, strike = true),
    )
  }

  test(
    "underline variants, indexed and RGB colours survive restore and reflow"
  ) {
    val s = new Screen(24, 4, 10)
    for (line <- Underline.values) {
      s.split("\u001b[4:" + line.ordinal + ";58:5:3mX")
      val pen = s.cell(line.ordinal).style
      assertEquals(pen.underline, line)
      assertEquals(pen.underlineColor, Color.Indexed(3))
      assert(!pen.bold && !pen.italic && !pen.faint)
    }
    s.split("\u001b[21;58;2;12;34;56m\u001b7\u001b[0m\u001b8中")
    val pen =
      Style(underline = Underline.Double, underlineColor = Color.Rgb(0x0c2238))
    assertEquals(s.cell(6).style, pen)
    s.write("\u001bP$qm\u001b\\")
    assertEquals(s.drain(), "\u001bP1$r0;4:2;58:2:12:34:56m\u001b\\")
    s.write("\u001b[58:2::12:34:56;4:99;58:5:256mA\u001b[59mB\u001b[24mC")
    assertEquals(s.cell(8).style, pen)
    assertEquals(s.cell(9).style, pen.copy(underlineColor = Color.Default))
    assertEquals(s.cell(10).style, Style.default)
    s.resize(6, 4)
    assertEquals(s.cell(6).style, pen)
  }

  test("DEC selective erase preserves both cells of a protected character") {
    val screen = new Screen(8, 2, 0)
    screen.write("a\u001b[1\"q中\u001b[0mB\u001b[2\"qX\u001b[3G\u001b[?K")
    assertEquals(screen.page.selection(0, 7), "a中B")
    screen.write("\u001b[?2J")
    assertEquals(screen.page.selection(0, 7), " 中B")
    assert(screen.cell(2).trailing)
    screen.write("\u001b[2J")
    assertEquals(screen.page.selection(0, 7), "")
  }
}
