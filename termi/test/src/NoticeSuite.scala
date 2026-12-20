package termi

import termi.vt.Cell

class NoticeSuite extends munit.FunSuite {
  private def notice(detail: String) = Notice.fallback(new Exception(detail))

  private def text(cells: Vector[Cell]): String = {
    val result = new java.lang.StringBuilder
    cells.foreach(_.appendTo(result))
    result.toString
  }

  test("wraps wide cells and combining marks without splitting a grapheme") {
    val n = notice("abc中文e\u0301")
    assertEquals(
      n.layout(4, 10).lines.map(text),
      Vector("abc", "中文", "e\u0301"),
    )
    assertEquals(n.layout(8, 10).lines.map(text), Vector("abc中文e\u0301"))
    assertEquals(n.layout(4, 1).lines.map(text), Vector("abc…"))
    assertEquals(n.layout(2, 1).lines.map(text), Vector("a…"))
    assertEquals(notice("中文").layout(2, 1).lines.map(text), Vector("…"))
  }

  test(
    "bounds a long diagnostic and leaves room for the close label and cursor"
  ) {
    val n = notice("文a" * 500)
    for (cols <- Seq(2, 11, 12, 20, 90); rows <- Seq(1, 2, 5, 20)) {
      val banner = n.layout(cols, rows)
      assertEquals(banner.lines.size, (rows / 2).max(1).min(5))
      assert(text(banner.lines.last).endsWith("…"))
      banner.lines.zipWithIndex.foreach { (line, i) =>
        val close = if (i == 0) banner.close.size else 0
        assert(line.map(_.width).sum + close + 2 * banner.margin <= cols)
      }
      if (rows > 1)
        for (cursor <- 0 until rows) {
          val start = banner.row(rows, cursor)
          assert(cursor < start || cursor >= start + banner.lines.size)
        }
    }
  }

  test("control characters from a configuration path stay plain text") {
    val message = notice("a\nb\u0000c\u001b[2J").layout(10, 8)
    assertEquals(message.lines.map(text).mkString, "a b c [2J")
  }
}
