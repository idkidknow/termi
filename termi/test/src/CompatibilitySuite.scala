package termi.vt

class CompatibilitySuite extends VtSuite {
  test("UK and graphics sets, shifts, saved designations and UTF-8") {
    val s = new Screen(30, 3, 0)
    s.split("\u001b(A#\u001b)0\u000eq\u000f#\u001b7\u001b(B\u001b8#")
    s.split("\u001b*0\u001b+B\u001bNq\u001bO##\u001bnx\u001bo#中")
    assertEquals(s.page.selection(0, 29), "£─££─#£│#中")
    s.split("\u001bNq\u001b[2b")
    assertEquals(s.page.selection(11, 13), "───")
  }

  test("HT and CHT preserve pending wrap at the rightmost column") {
    for (ht <- List("\t", "\u001b[I", "\u001b[1I")) {
      val s = new Screen(16, 3, 0)
      s.split((ht + "*") * 4)
      assertEquals(s.page.selection(0, 31), "        *      **       *")
      assertEquals(s.page.cursor, 25)
    }
  }

  test("REP repeats one complete graphic, not the previous REP") {
    val s = new Screen(12, 4, 0)
    s.split("+\u001b[b\u001b[10b")
    assertEquals(s.page.selection(0, 11), "++")
    s.split("\r\ne\u0301\u001b[3b中\u0301\u001b[2b")
    assertEquals(s.page.selection(12, 23), "e\u0301" * 4 + "中\u0301" * 3)
    assertEquals(s.page.x, 10)
    s.split("\r\nx\u001b[1m\u001b[bY\r\u001b[2b")
    assertEquals(s.page.selection(24, 35), "xY")
    s.split(
      "\r\n\u001b]8;;https://example.org\u0007A\u001b[2b\u001b]8;;\u0007\u001b[b"
    )
    assertEquals(s.page.selection(36, 47), "AAA")
    assertEquals(s.link(38), Some("https://example.org"))
    assertEquals(s.link(39), None)
  }

  test(
    "reverse screen preserves both colours of erased cells and DECALN"
  ) {
    val s = new Screen(8, 3, 0)
    s.split("\u001b[33;44m\u001b#8\u001b[2;3H\u001b[3X\u001b[?5h")
    assert(s.reverseVideo)
    val colors = Style(fg = Color.Indexed(3), bg = Color.Indexed(4))
    assertEquals(s.cell(0), Cell('E', style = colors))
    assertEquals(s.cell(10), Cell(0, style = colors))
    s.write("\u001b[4;7m\u001b[2K")
    assertEquals(s.cell(9), Cell(0, style = colors))
  }

  test("horizontal margins, DECOM, status and column edits") {
    val s = new Screen(8, 4, 10)
    s.write("00000000\r\nabcdefgh\r\nABCDEFGH\r\n99999999")
    s.split("\u001b[?69h\u001b[3;6s\u001b[2;3r\u001b[?6h\u001b[1;2H")
    s.split("\u001b[6n\u001b[?69$p\u001bP$qs\u001b\\\u001bP$qr\u001b\\")
    assertEquals(
      s.drain(),
      "\u001b[1;2R\u001b[?69;1$y\u001bP1$r3;6s\u001b\\\u001bP1$r2;3r\u001b\\",
    )
    s.split("\u001b[1'}")
    assertEquals(
      s.page.selection(0, 31),
      "00000000\nabc degh\nABC DEGH\n99999999",
    )
    s.write("\u001b[2'~")
    assertEquals(s.page.selection(8, 23), "abce  gh\nABCE  GH")
    s.write(
      "\u001b[2d\u001b[3G\u001b[6n\u001b[?6l\u001b[?69l\u001b[?69$p\u001bP$qs\u001b\\"
    )
    assertEquals(s.drain(), "\u001b[2;3R\u001b[?69;2$y\u001bP1$r1;8s\u001b\\")
    assertEquals(s.page.history, 0)
  }

  test(
    "scroll, reverse index, ICH and DCH do not overwrite side columns"
  ) {
    val s = new Screen(8, 4, 10)
    s.write("00000000\r\nabcdefgh\r\nABCDEFGH\r\n99999999")
    s.write("\u001b[?69h\u001b[3;6s\u001b[2;3r\u001b[3;4H\n")
    assertEquals(
      s.page.selection(0, 31),
      "00000000\nabCDEFgh\nAB    GH\n99999999",
    )
    s.write("\u001b[2;3H\u001bM")
    assertEquals(s.page.selection(8, 23), "ab    gh\nABCDEFGH")
    s.write("\u001b[3;4H\u001b[2@x\u001b[P")
    assertEquals(s.page.selection(16, 23), "ABCxD GH")
    s.write("\u001b[1;4H\u001b[21L\u001b[4P\u001b[3'~")
    assertEquals(s.page.selection(0, 7), "00000000")
    assertEquals(s.page.history, 0)
  }

  test(
    "tabs, delayed wrap and horizontal index within nonzero margins"
  ) {
    val s = new Screen(10, 4, 10)
    s.split("\u001b[?69h\u001b[3;7s\u001b[?6habcdeF")
    assertEquals(s.page.selection(0, 19), "  abcde\n  F")
    assert(!s.page(1).continued)
    s.write("\r\t\u001b[6n\u001b9\u001b[H\u001b6")
    assertEquals(s.drain(), "\u001b[2;5R")
    assertEquals(s.page.selection(0, 9), "   bcde")
  }

  test("inserting and deleting rows retain the cursor column") {
    val s = new Screen(10, 5, 0)
    s.write("\u001b[2;8H\u001b[L*\u001b[3;8H\u001b[M*")
    assertEquals(s.page.selection(10, 29), "       *\n       *")
  }

  test("obsolete line attributes do not disturb UTF-8 or cursor addressing") {
    val s = new Screen(10, 2, 0)
    s.split("中\u001b#3ab\u001b#4cd\u001b#5\u001b#6xy\u001b[6n")
    assertEquals(s.page.selection(0, 9), "中abcdxy")
    assertEquals(s.drain(), "\u001b[1;9R")
  }

  test(
    "DECSC on either screen, 1048 and 1049 use the right save slot"
  ) {
    for ((mode, expected) <- List(47 -> "7;5", 1047 -> "9;7", 1049 -> "23;1")) {
      val s = new Screen(80, 24, 5)
      s.write("\u001b[7;5H\u001b7")
      if (mode == 1047) s.write("\u001b[9;7H\u001b[?1048h")
      s.split(
        s"\u001b[23;1H\u001b[?${mode}h\u001b[15;7H\u001b7\u001b[?${mode}l"
      )
      s.write("\u001b[H\u001b8")
      if (mode == 1047) s.write("\u001b[?1048l")
      s.write("\u001b[6n")
      assertEquals(s.drain(), s"\u001b[${expected}R")
    }
  }
}
