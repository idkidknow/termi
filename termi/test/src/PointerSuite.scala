package termi.vt

import termi.Grid

class PointerSuite extends VtSuite {
  test("SGR-Pixels composes with tracking, drag, release and wheel events") {
    val s = new Screen(20, 4, 0)
    val r = s.reports
    s.split(
      "\u001b[?1016$p\u001b[?1002;1006h\u001b[?1016h\u001b[?1006l\u001b[?1006$p\u001b[?1016$p"
    )
    assertEquals(s.drain(), "\u001b[?1016;2$y\u001b[?1006;2$y\u001b[?1016;1$y")
    r.mouseMove(3, 618, 0)
    r.mouseButton(1, true, 0)
    r.mouseMove(3, 619, 0)
    r.mouseMove(3, 619, 0)
    r.mouseButton(1, false, 0)
    r.mouseButton(4, true, 0)
    assertEquals(
      s.drain(),
      "\u001b[<0;619;4M\u001b[<32;620;4M\u001b[<0;620;4m\u001b[<64;620;4M",
    )
    s.write("\u001b[?1003h\u001b[?1006h")
    r.mouseMove(1, 1, 0)
    s.write("\u001b[?1016h")
    r.mouseMove(1, 1, 0)
    assertEquals(s.drain(), "\u001b[<35;2;2M" * 2)
    s.write("\u001b[!p\u001b[?1016$p")
    assertEquals(s.drain(), "\u001b[?1016;2$y")
  }

  test(
    "fractional scaling converts logical coordinates to clamped text pixels"
  ) {
    val grid = Grid(127, 100, 10, 19, 7, 8, 150)
    assertEquals(grid.pixelX(4), 0)
    assertEquals(grid.pixelX(17), 14)
    assertEquals(grid.pixelY(15.5), 11)
    assertEquals(grid.pixelX(100), 109)
    assertEquals(grid.pixelY(79), 75)
  }

  test(
    "alternate scrolling defaults to configuration until the application overrides it"
  ) {
    for (start <- List(true, false)) {
      val s = new Screen(20, 4, 0, scrollDefault = start)
      assertEquals(s.alternateScroll, start)
      s.split(
        "\u001b[?1007h\u001b[?1007$p\u001b[?1049h\u001b[?1007l\u001b[?1007$p"
      )
      assertEquals(s.drain(), "\u001b[?1007;1$y\u001b[?1007;2$y")
      assert(!s.alternateScroll)
      s.write("\u001b[!p")
      assertEquals(s.alternateScroll, start)
      s.write("\u001b[?1007h\u001bc")
      assertEquals(s.alternateScroll, start)
    }
  }

  test(
    "OSC 22 keeps separate pointer stacks and answers only with known names"
  ) {
    val s = new Screen(20, 4, 0)
    def send(body: String): Unit = s.split("\u001b]22;" + body + "\u001b\\")
    def check(value: String): Unit = {
      send("?__current__")
      assertEquals(s.drain(), "\u001b]22;" + value + "\u001b\\")
    }
    send("?pointer,crosshair,no-such-name,wait,__default__,__grabbed__")
    assertEquals(s.drain(), "\u001b]22;1,1,0,1,text,text\u001b\\")
    check("0")
    send("pointer")
    send(">grab,grabbing")
    send("=wait")
    send("unknown")
    check("wait")
    send("<")
    check("grab")
    s.write("\u001b[?1049h")
    check("0")
    send("ew-resize")
    s.write("\u001b[?1049l")
    check("grab")
    send("<")
    check("pointer")
    s.write("\u001b[?1049h")
    check("ew-resize")
    s.write("\u001b[!p")
    check("0")
    s.write("\u001b[?1049l")
    check("0")
    send(">pointer," + "wait," * 16)
    for (_ <- 0 until 16) send("<")
    check("0")
    send("help")
    send("")
    check("0")
    send("progress")
    s.write("\u001bc")
    check("0")
    val unsupported = new Screen(20, 4, 0, hasPointerShapes = false)
    unsupported.write("\u001b]22;pointer\u0007\u001b]22;?pointer\u0007")
    assertEquals(unsupported.drain(), "")
    assertEquals(unsupported.page.pointer.current, None)
  }
}
