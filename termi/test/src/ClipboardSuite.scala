package termi.vt

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

class ClipboardSuite extends VtSuite {
  private val osc = "\u001b]52;"
  private val st = "\u001b\\"
  private val bel = "\u0007"
  private val ms = "\u001bP+q4d73" + st

  private def take(s: Screen) =
    s.takeClipboardWrite().map(bytes => new String(bytes, UTF_8))

  private def focusedScreen(): Screen = {
    val s = new Screen(20, 4, 0)
    s.focus(true)
    s
  }

  test("OSC 52 accepts UTF-8 and only commits a complete clipboard write") {
    val s = focusedScreen()
    val text = "复制 👍🏽 é\nsecond line\r\n"
    val data = Base64.getEncoder.encodeToString(text.getBytes(UTF_8))
    for (target <- List("c", "", "pc"); end <- List(st, bel, "\u009c")) {
      s.split(osc + target + ";" + data)
      assertEquals(take(s), None)
      s.split(end)
      assertEquals(take(s), Some(text))
      assertEquals(take(s), None)
    }
    assertEquals(s.page.cursor, 0)
    assertEquals(s.drain(), "")
    assert(!s.takeBell())
  }

  test("queries, non-clipboard selectors and invalid data have no effect") {
    val s = focusedScreen()
    for (
      body <- List(
        "c;?",
        ";?",
        "cp;?",
        "p;?",
        "s;?",
        "p;YQ==",
        "x;YQ==",
        "cx;YQ==",
        "c",
        "c;",
        "c;A",
        "c;YQ=",
        "c;YQ===",
        "c;YQ==YQ==",
        "c;YQ!!",
        "c\n;YQ==",
        "c;Y Q==",
        "c;Y\nQ==",
        "c;Y\u007fQ==",
        "c;Yé==",
        "c;/w==",
        "c;4oI=",
        "c;YQBi",
      )
    ) {
      s.split(osc + body + st)
      assertEquals(take(s), None, body)
      assertEquals(s.drain(), "", body)
    }
    s.write(
      osc + "c;YQ==" + st + osc + "c;Yg==" + bel +
        osc + "c;?" + st + osc + "c;////" + st + "\u001b[5n"
    )
    assertEquals(take(s), Some("b"))
    assertEquals(s.drain(), "\u001b[0n")
    assertEquals(s.page.cursor, 0)
    s.split("\u001b]5\t2;c;YQ==" + st + "\u001b]2;safe\ttitle" + bel)
    assertEquals(take(s), None)
    assertEquals(s.takeTitle(), Some("safetitle"))
  }

  test("cancellation, interrupted ST and EOF discard partial writes") {
    val s = focusedScreen()
    for (cancel <- List("\u0018", "\u001a", "\u001b[0m")) {
      s.split(osc + "c;YQ==" + cancel + "x")
      assertEquals(take(s), None)
    }
    s.split(osc + "c;YQ==\u001b")
    s.finishInput()
    assertEquals(take(s), None)
    assertEquals(s.page.selection(0, 2), "xxx")
    s.write(osc + ";Yg==" + st)
    assertEquals(take(s), Some("b"))
  }

  test("the 1 MiB limit applies after decoding and is specific to OSC 52") {
    val s = focusedScreen()
    for (extra <- List(0, 1, 3)) {
      val bytes = Array.fill[Byte](Osc52.maxBytes + extra)('x'.toByte)
      s.split(osc + "c;")
      Base64.getEncoder
        .encode(bytes)
        .grouped(8191)
        .foreach(b => s.feed(b, b.length))
      assertEquals(take(s), None)
      s.split(st + "x")
      val result = s.takeClipboardWrite()
      if (extra == 0) assert(result.exists(_.sameElements(bytes)))
      else assertEquals(result, None)
    }
    s.write("\u001b]2;" + "a" * 10000 + bel + osc + ";YQ==" + bel)
    assertEquals(s.takeTitle(), None)
    assertEquals(take(s), Some("a"))
    assertEquals(s.page.selection(0, 2), "xxx")
  }

  test("a clipboard transfer cannot cross a change in focus") {
    val s = new Screen(20, 4, 0)
    val write = osc + "c;YQ==" + st
    for (i <- 2 until write.length) {
      s.focus(false)
      s.write(write.take(i))
      s.focus(true)
      s.write(write.drop(i))
      assertEquals(take(s), None, s"background prefix $i")
      s.write(write.take(i))
      s.focus(false)
      s.focus(true)
      s.write(write.drop(i))
      assertEquals(take(s), None, s"focus lost at $i")
    }
    s.write(write)
    s.focus(false)
    assertEquals(take(s), None)
    s.focus(true)
    s.write(write)
    assertEquals(take(s), Some("a"))
  }

  test("XTGETTCAP reports Ms only when OSC 52 writes are available") {
    val s = new Screen(20, 4, 0)
    s.split(ms)
    assertEquals(
      s.drain(),
      "\u001bP1+r4D73=1B5D35323B25703125733B257032257307" + st,
    )
    val off = new Screen(20, 4, 0, osc52Write = false)
    off.focus(true)
    off.split(ms + osc + "c;YQ==" + bel + "\u001bc" + osc + ";YQ==" + st)
    assertEquals(off.drain(), "\u001bP0+r4D73" + st)
    assertEquals(take(off), None)
  }
}
