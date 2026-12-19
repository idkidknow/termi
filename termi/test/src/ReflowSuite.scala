package termi.vt

import scala.util.Random

class ReflowSuite extends VtSuite {
  test(
    "7,200 mixed-width resizes keep Chinese labels attached to their destinations"
  ) {
    val random = new Random(0x7e12)
    val url = "https://a/中文abc文B测试1234#hi"
    val target = "https://ex.test/"
    for (k <- 0 until 60) {
      val s = new Screen(4 + k % 22, 5, 500)
      s.write(
        url + "\r\n!\u001b]8;;" + target + "\u0007中文联系链接测试\u001b]8;;\u0007."
      )
      for (i <- 0 until 120) {
        val w = 2 + random.nextInt(37)
        val h = 2 + random.nextInt(12)
        s.resize(w, h)
        s.page.scroll(1000)
        if (!s.link(0).contains(url))
          fail(s"lost plain link at run $k, resize $i, ${w}x$h: ${s.link(0)}")
        var more = true
        while (more) {
          var pos = 0
          while (pos < w * h) {
            val cell = s.cell(pos)
            if (cell.code > 127 && (cell.width != 2 || s.link(pos).isEmpty))
              fail(s"unlinked wide character at $pos after ${w}x$h")
            if (
              (cell.code == '!' || cell.code == '.' || (cell.blank && !cell.trailing)) &&
              s.link(pos).isDefined
            )
              fail(s"link on punctuation or padding at $pos after ${w}x$h")
            if (cell.link.nonEmpty && !s.link(pos).contains(target))
              fail(s"wrong OSC 8 target at $pos after ${w}x$h")
            pos += 1
          }
          more = s.page.scroll(-h)
        }
      }
    }
  }

  test(
    "row edits, scroll regions and alternate pages preserve the grid invariants"
  ) {
    val random = new Random(0x7e13)
    val s = new Screen(10, 5, 23)
    val ops = Vector(
      "中",
      "ab",
      " ",
      "。\u0301",
      "\r\n",
      "\b",
      "\t",
      "\n",
      "\u001bM",
      "\u001b7",
      "\u001b8",
      "\u001b[2@",
      "\u001b[P",
      "\u001b[3X",
      "\u001b[K",
      "\u001b[1K",
      "\u001b[0J",
      "\u001b[2J",
      "\u001b[3J",
      "\u001b[1L",
      "\u001b[2M",
      "\u001b[3S",
      "\u001b[T",
      "\u001b[2;4r",
      "\u001b[?69h",
      "\u001b[?69l",
      "\u001b[2;5s",
      "\u001b[1'}",
      "\u001b[2'~",
      "\u001b6",
      "\u001b9",
      "\u001b[r",
      "\u001b[?6h",
      "\u001b[?6l",
      "\u001b[4h",
      "\u001b[4l",
      "\u001b[?7l",
      "\u001b[?7h",
      "\u001b[?1049h",
      "\u001b[?1049l",
      "\u001b[31;46m",
      "\u001b[0m",
    )
    for (i <- 0 until 20000) {
      random.nextInt(12) match {
        case 0 => s.resize(2 + random.nextInt(15), 1 + random.nextInt(8))
        case 1 => s.page.scroll(random.nextInt(47) - 23)
        case 2 =>
          s.write(s"\u001b[${1 + random.nextInt(9)};${1 + random.nextInt(17)}H")
        case _ => s.write(ops(random.nextInt(ops.length)))
      }
      val p = s.page
      if (
        p.x < 0 || p.y < 0 || p.y >= p.rows || p.x >= p.cols ||
        p.top < p.first || p.top > p.live || p.history > 23 || p.history < 0 ||
        (s.alternate && p.history > 0)
      ) fail(s"invalid bounds after operation $i")
      var y = 0
      while (y < p.rows) {
        val line = p(y)
        if (line.columns != p.cols)
          fail(s"invalid row length after operation $i")
        var x = 0
        while (x < p.cols) {
          if (
            line(x).trailing != (line(x - 1).width == 2) ||
            (x == p.cols - 1 && line(x).width == 2)
          )
            fail(s"orphaned wide cell at $x,$y after operation $i")
          x += 1
        }
        y += 1
      }
    }
  }
}
