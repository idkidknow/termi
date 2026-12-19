package termi.vt

import scala.io.Source
import scala.util.Using

class UnicodeSuite extends VtSuite {
  private def cases(path: String)(check: String => Unit): Int = {
    var count = 0
    Using.resource(Source.fromFile(path, "UTF-8")) { file =>
      file.getLines().foreach { line =>
        val data = line.takeWhile(_ != '#').trim
        if (data.nonEmpty) { check(data); count += 1 }
      }
    }
    count
  }

  private def hex(s: String): Int = Integer.parseInt(s, 16)

  test("Unicode GraphemeBreakTest: every boundary, including GB9c and GB11") {
    val path = sys.env("TERMI_UCD") + "/auxiliary/GraphemeBreakTest.txt"
    val count = cases(path) { data =>
      val cluster = new Grapheme
      val fields = data.split(" +")
      var i = 0
      while (i < fields.length - 1) {
        assertEquals(
          cluster.push(hex(fields(i + 1))),
          fields(i) == "÷",
          s"$data at $i",
        )
        i += 2
      }
    }
    assert(count >= 853)
  }

  test(
    "all fully qualified Unicode emoji fit one double-width cluster, byte by byte"
  ) {
    var checked = 0
    val s = new Screen(10, 2, 0)
    cases(sys.env("TERMI_EMOJI_TEST")) { data =>
      val fields = data.split(";")
      if (fields(1).trim == "fully-qualified") {
        val cps = fields(0).trim.split(" +").map(hex)
        val text = new String(cps, 0, cps.length)
        s.split("\r" + text)
        assertEquals(s.page.x, 2, data)
        assertEquals(s.cell(0).width, 2, data)
        assert(s.cell(1).trailing, data)
        assertEquals(s.page.selection(1, 1), text, data)
        checked += 1
      }
    }
    assert(checked >= 3900)
  }

  test("every registered emoji variation selector has the requested width") {
    val path = sys.env("TERMI_UCD") + "/emoji/emoji-variation-sequences.txt"
    val s = new Screen(6, 2, 0)
    val count = cases(path) { data =>
      val cps = data.takeWhile(_ != ';').trim.split(" +").map(hex)
      val text = new String(cps, 0, cps.length)
      val width = if (cps.last == 0xfe0e) 1 else 2
      s.split("\rabc" + text)
      assertEquals(s.page.x, 3 + width, data)
      assertEquals(s.page.selection(3, 2 + width), text, data)
    }
    assertEquals(count, 742)
  }

  test(
    "valid selectors and emoji modifiers, flags, Hangul, Indic and ambiguous widths"
  ) {
    val samples = List(
      "A\ufe0f" -> 1,
      "中\ufe0e" -> 2,
      "❤" -> 1,
      "❤️" -> 2,
      "⌚︎" -> 1,
      "☝🏽" -> 2,
      "🇨🇳" -> 2,
      "1\u20e3" -> 2,
      "Ω" -> 1,
      "각" -> 2,
      "क्ष" -> 1,
      "e" + "\u0301" * 20 -> 1,
      "\u0600a" -> 1,
      "👩🏾‍🚀" -> 2,
      "👨‍👩‍👦‍👦" -> 2,
    )
    for ((text, width) <- samples) {
      val s = new Screen(16, 2, 0)
      s.split(text)
      assertEquals(s.page.x, width, text)
      assertEquals(s.page.selection(0, width - 1), text)
      assertEquals(Grapheme.cells(text).toList, List(s.cell(0)))
    }
    val flags = Grapheme.cells("🇨🇳🇬🇧🇺").map(_.width).toList
    assertEquals(flags, List(2, 2, 1))
  }

  test(
    "selectors repair the last column, insert mode and a scroll with full history"
  ) {
    val s = new Screen(4, 2, 1)
    s.split("xyz❤️!")
    assert(s.page(0).padding && s.page(1).continued)
    assertEquals(s.page.selection(0, 7), "xyz❤️!")
    s.resize(8, 2)
    assertEquals(s.page.selection(0, 7), "xyz❤️!")
    assertEquals(s.page.x, 6)
    s.split("\u001bcabcde\r\u001b[4h❤️")
    assertEquals(s.page.selection(0, 7), "❤️abcde")
    s.split("\u001bcabcde\r⌚︎")
    assertEquals(s.page.selection(0, 7), "⌚︎bcde")
    s.resize(4, 2)
    s.split("\u001bcOld\r\nTop\r\nabc⌚︎")
    assertEquals(s.page.selection(0, 11), "Old\nTop\nabc⌚︎")
    assert(s.page.wrapPending && s.page.x == 3)
  }

  test(
    "2027 negotiation, reset and control boundaries are independent of PTY reads"
  ) {
    val s = new Screen(24, 2, 0)
    s.split("\u001b[?2027$p\u001b[?2027l👩‍💻\u001b[6n\u001b[?2027$p")
    assertEquals(s.drain(), "\u001b[?2027;1$y\u001b[1;5R\u001b[?2027;2$y")
    s.split("\u001b[?2027h👩‍💻\u001b[6n")
    assertEquals(s.drain(), "\u001b[1;7R")
    s.split("\u001b[?2027l\u001bc👩‍💻\u001b[2b")
    assertEquals(s.page.selection(0, 5), "👩‍💻" * 3)
    s.split("\u001b[H\u001b[2K\u0301a")
    assertEquals(s.page.selection(0, 5), "a")
  }

  test(
    "OSC 8, selection from the tail, word grouping and reflow preserve complete clusters"
  ) {
    val s = new Screen(5, 4, 40)
    val url = "https://example.org/"
    val text = "👨‍👩‍👧‍👦"
    s.split("ab\u001b]8;;" + url + "\u0007" + text + "\u001b]8;;\u0007cd")
    assertEquals(s.link(3), Some(url))
    assertEquals(s.page.wordAt(3), (2L, 3L))
    assertEquals(s.page.selection(3, 3), text)
    for (width <- List(2, 3, 6, 5, 8)) {
      s.resize(width, 4)
      assertEquals(
        s.page.selection(0, s.page.end * width - 1).trim,
        "ab" + text + "cd",
      )
    }
  }

  test("retention is bounded even for an unterminated cluster") {
    val s = new Screen(8, 2, 0)
    s.write("x" + "\u0301" * 100000 + "ok")
    assertEquals(s.cell(0).combining.length, Grapheme.limit - 1)
    assertEquals(s.page.selection(1, 2), "ok")
    assertEquals(s.page.x, 3)
  }

  test(
    "a resize between the joiner and the next scalar preserves the cluster"
  ) {
    val s = new Screen(5, 4, 4)
    s.split("abc👩‍")
    s.resize(4, 5)
    s.split("💻!")
    assertEquals(s.page.selection(0, 7), "abc👩‍💻!")
    assertEquals(s.page.x, 3)
  }

  test("a suppressed wrap never overwrites the neighbour with half a cluster") {
    val s = new Screen(5, 2, 0)
    s.split("abcdX\u001b[?7l❤️\u0301")
    assertEquals(s.page.selection(0, 4), "abcdX")
    s.split("⌚︎")
    assertEquals(s.page.selection(0, 4), "abcd⌚︎")
  }
}
