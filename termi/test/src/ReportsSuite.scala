package termi.vt

import termi.input.Keys

class ReportsSuite extends VtSuite {
  test("arrow keys, function keys, Alt prefixes and control bytes") {
    import Keys.*
    val s = new Screen(20, 4, 0)
    def key(sym: Int, mods: Int = 0) = Keys.encode(s.reports, sym, mods)
    assertEquals(key(0xff52), "\u001b[A")
    s.write("\u001b[?1h")
    assertEquals(key(0xff52), "\u001bOA")
    assertEquals(key(0xff53, Ctrl), "\u001b[1;5C")
    assertEquals(key(0xffbe), "\u001bOP")
    assertEquals(key(0xffc8), "\u001b[23~")
    assertEquals(key(0xffc9, Shift | Ctrl), "\u001b[24;6~")
    assertEquals(key(0xff0d), "\r")
    assertEquals(key(0xfe20, Shift), "\u001b[Z")
    assertEquals(key('c', Ctrl), "\u0003")
    assertEquals(key(' ', Ctrl), "\u0000")
    assertEquals(key('@', Alt | Ctrl), "\u001b\u0000")
    assertEquals(key('z', Alt), "\u001bz")
    assertEquals(key(0x01004e2d, Alt), "\u001b中")
    assertEquals(key(0xffe1, Shift), "")
    s.write("\u001b=\u001b[20h")
    assertEquals(key(0xff8d), "\u001bOM")
    assertEquals(key(0xffb2), "\u001bOr")
    assertEquals(key(0xff0d), "\r\n")
  }

  test("drag reports and wheel buttons use SGR one-based cell coordinates") {
    val s = new Screen(20, 4, 0)
    s.write("\u001b[?1002;1006h")
    val r = s.reports
    r.mouseMove(1, 7, 4)
    assertEquals(s.drain(), "")
    r.mouseButton(1, true, 4)
    r.mouseMove(1, 8, 4)
    r.mouseButton(1, false, 4)
    r.mouseMove(1, 9, 4)
    assertEquals(s.drain(), "\u001b[<16;8;2M\u001b[<48;9;2M\u001b[<16;9;2m")
    r.mouseButton(5, true, 0)
    r.mouseButton(5, false, 0)
    assertEquals(s.drain(), "\u001b[<65;10;2M")
    s.write("\u001b[?1003h")
    r.mouseMove(1, 10, 0)
    assertEquals(s.drain(), "\u001b[<35;11;2M")
  }

  test("DECRQM, DSR, DECRQSS, cell size and colour queries are streamed") {
    val s = new Screen(20, 4, 0)
    s.split("\u001b[?25$p\u001b[?2004$p\u001b[?9999$p\u001b[5n\u001b[18t")
    assertEquals(
      s.drain(),
      "\u001b[?25;1$y\u001b[?2004;2$y\u001b[?9999;0$y\u001b[0n\u001b[8;4;20t",
    )
    s.split("\u001b[6 q\u001bP$q q\u001b\\\u001b]11;?\u0007")
    assertEquals(
      s.drain(),
      "\u001bP1$r6 q\u001b\\\u001b]11;rgb:1515/1919/1f1f\u0007",
    )
  }

  test("size reports track cell metrics, reflow and repeated DECSET 2048") {
    val s = new Screen(20, 4, 0)
    val query = "\u001b[?2048$p"
    val enable = "\u001b[?2048h"
    val sizes = "\u001b[14t\u001b[16t\u001b[18t"
    s.resize(20, 4, 9, 17)
    s.split("ab" + query + sizes + "\u001b[14;2t\u001b[48t")
    assertEquals(
      s.drain(),
      "\u001b[?2048;2$y\u001b[4;68;180t\u001b[6;17;9t\u001b[8;4;20t",
    )
    s.split(enable + query + enable)
    val initial = "\u001b[48;4;20;68;180t"
    assertEquals(s.drain(), initial + "\u001b[?2048;1$y" + initial)
    val generation = s.generation
    s.resize(20, 4, 11, 23)
    s.resize(20, 4, 11, 23)
    assertEquals(s.generation, generation)
    assertEquals(s.page.cursor, 2)
    assertEquals(s.drain(), "\u001b[48;4;20;92;220t")
    s.write("\u001b[?1049h")
    s.resize(12, 5)
    s.write("\u001b[?1049l" + sizes)
    assertEquals(
      s.drain(),
      "\u001b[48;5;12;115;132t\u001b[4;115;132t\u001b[6;23;11t\u001b[8;5;12t",
    )
    for (off <- List("\u001b[?2048l", "\u001b[!p", "\u001bc")) {
      s.write(enable + off)
      s.drain()
      s.resize(s.page.cols + 1, 5)
      s.write(query + "\u001b[16t")
      assertEquals(s.drain(), "\u001b[?2048;2$y\u001b[6;23;11t")
    }
  }

  test("private DSR 996 follows the configured background only") {
    for (
      (bg, mode) <- List(
        0x101010 -> 1,
        0xffffff -> 2,
        0x00ff00 -> 2,
        0x0000ff -> 1,
      )
    ) {
      val colors = termi.config.Options.defaults.colors.copy(background = bg)
      val s = new Screen(20, 4, 0, colors = colors)
      s.split("\u001b[996n\u001b[?996n\u001b[?5h\u001b[107mA\u001b[?996n")
      assertEquals(s.drain(), s"\u001b[?997;${mode}n" * 2)
    }
  }

  test("batched OSC queries preserve order and match each query's terminator") {
    val s = new Screen(20, 4, 0)
    val bel = "\u0007"
    def color(which: String, rgb: String, end: String = "\u001b\\") =
      s"\u001b]$which;rgb:$rgb$end"
    val bg = color("11", "1515/1919/1f1f")
    val cursor = color("12", "c6c6/d5d5/e9e9")
    s.split("\u001b]10;?;?;?;?\u0007\u001b]11;?;?\u001b\\")
    assertEquals(
      s.drain(),
      color("10", "d8d8/dede/e9e9", bel) +
        color("11", "1515/1919/1f1f", bel) + color(
          "12",
          "c6c6/d5d5/e9e9",
          bel,
        ) + bg + cursor,
    )
    s.split("\u001b]10;#ffffff;?;?\u001b\\\u001b]10;?\u0007")
    assertEquals(s.drain(), bg + cursor + color("10", "ffff/ffff/ffff", bel))
    s.split("\u001b]4;2;#abc;2;?\u0007")
    assertEquals(s.drain(), color("4;2", "aaaa/bbbb/cccc", bel))
    s.split("\u001b]4;255;?;256;?;1;#fff;-1;?;x;?;1;?;16;?;2\u001b\\")
    assertEquals(
      s.drain(),
      color("4;255", "eeee/eeee/eeee") + color("4;1", "ffff/ffff/ffff") +
        color("4;16", "0000/0000/0000"),
    )
  }

  test("XTGETTCAP answers each valid name, including booleans and misses") {
    val s = new Screen(20, 4, 0)
    val dcs = "\u001bP"
    val st = "\u001b\\"
    s.split(dcs + "+q544e;1234;436F;;xx;123;5463;536d756c78" + st)
    assertEquals(
      s.drain(),
      dcs + "1+r544E=7465726D69" + st + dcs + "0+r1234" + st +
        dcs + "1+r436F=323536" + st + dcs + "1+r5463" + st +
        dcs + "1+r536D756C78=1B5B343A25703125646D" + st,
    )
    s.write(dcs + "+q" + "5463;" * 2000 + st + dcs + "+q5463\u0018OK")
    assertEquals(s.drain(), "")
    assertEquals(s.page.selection(0, 1), "OK")
  }

  test("controls always use ESC sequences and preserve pasted UTF-8") {
    val s = new Screen(20, 4, 0)
    s.split("\u001b G\u001b[6n\u001b[?1004;2004h")
    s.reports.focus(true)
    s.reports.text("中文", paste = true)
    assertEquals(s.drain(), "\u001b[1;1R\u001b[I\u001b[200~中文\u001b[201~")
  }

  test(
    "synchronized output freezes only presentation across consecutive updates"
  ) {
    val s = new Screen(10, 3, 0)
    val start = "\u001b[?2026h"
    val end = "\u001b[?2026l"
    val query = "\u001b[?2026$p"
    s.split(
      query + "A" + start + "\rB\u001b[?25l\u001b[?5h" + query + "\u001b[6n"
    )
    assertEquals(s.drain(), "\u001b[?2026;2$y\u001b[?2026;1$y\u001b[1;2R")
    assertEquals(s.cell(0).code, 'B'.toInt)
    assertEquals(s.display.visible(0)(0).code, 'A'.toInt)
    assert(s.display.cursorVisible && !s.display.reverseVideo)
    s.write(end + start + "\rC")
    assertEquals(s.display.visible(0)(0).code, 'B'.toInt)
    assert(!s.display.cursorVisible && s.display.reverseVideo)
    val deadline = s.syncDeadline
    assert(deadline != Long.MaxValue)
    s.write(start)
    assertEquals(s.syncDeadline, deadline)
    assert(!s.expireSync(deadline - 1))
    assert(s.expireSync(deadline))
    assertEquals(s.display.visible(0)(0).code, 'C'.toInt)
    for (reset <- List(end, "\u001b[!p", "\u001bc")) {
      s.write(start + reset + query)
      assertEquals(s.drain(), "\u001b[?2026;2$y")
      assertEquals(s.syncDeadline, Long.MaxValue)
    }
    s.write(start)
    s.resize(8, 4)
    assertEquals(s.syncDeadline, Long.MaxValue)
  }

  test("cursor blink requests, restoration and reports use the active style") {
    val s = new Screen(20, 4, 0, CursorShape.Beam)
    s.split("\u001b[?12$p\u001b[3 q\u001b[?12$p\u001bP$q q\u001b\\")
    assertEquals(s.drain(), "\u001b[?12;2$y\u001b[?12;1$y\u001bP1$r3 q\u001b\\")
    assert(s.blink && s.shape == CursorShape.Underline)
    s.write("\u001b7\u001b[?12l")
    assert(!s.blink)
    s.write("\u001b8")
    assert(s.blink)
    s.write("\u001b[0 q")
    assert(!s.blink && s.shape == CursorShape.Beam)
    s.write("\u001b[?12h\u001b[?1049h\u001b[4 q\u001b[?1049l")
    assert(s.blink && s.shape == CursorShape.Beam)
    s.write("\u001b[!p")
    assert(!s.blink && s.shape == CursorShape.Beam)
  }
}
