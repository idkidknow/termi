package termi.vt

class LinksSuite extends VtSuite {
  private val url = "https://example.org/?x=1&y=2"
  private val longUrl =
    "https://example.org/abcdefghijklmnopqrstuvwxyz?key=value#anchor"

  private def label(url: String, text: String, params: String = "") =
    s"\u001b]8;$params;$url\u0007$text\u001b]8;;\u0007"

  test(
    "OSC 8 holds a single destination over split UTF-8, spaces and wide characters"
  ) {
    val s = new Screen(18, 4, 6)
    s.split(s"\u001b]8;id=7;$url\u001b\\中文 ok\u001b]8;;\u001b\\ end")
    (0 until 7).foreach(i => assertEquals(s.link(i), Some(url)))
    val hover = s.at(0).get
    assert(
      hover.preview && hover.covers(0, s.cell(0)) && !hover.covers(7, s.cell(7))
    )
    assertEquals(s.link(7), None)
    s.write("\r\n" + label(url, "test", "foo=1:id=7"))
    assertEquals(s.link(18), Some(url))
    assert(hover.covers(21, s.cell(21)))
    s.write("\u001b[2;1H\u001b[2@")
    assertEquals(s.link(18), None)
    assertEquals(s.link(20), Some(url))
    s.write("\u001b[2;3Hab")
    assertEquals(s.link(20), None)
    assertEquals(s.link(22), Some(url))
    s.write("\u001b[?1049h\u001b[Halt")
    assertEquals(s.link(0), None)
    s.write("\u001b[?1049l")
    assertEquals(s.link(0), Some(url))
    s.write("\u001b[2;1H\u001b[2K")
    assertEquals(s.link(22), None)
    s.write("\r\nline3\r\nline4\r\nline5\r\nline6")
    assertEquals(s.link(0), None)
    assert(s.page.scroll(2))
    assertEquals(s.link(1), Some(url))
    s.resize(24, 6)
    assertEquals(s.link(0), Some(url))
  }

  test(
    "unsafe schemes, malformed authorities and oversized OSCs never activate"
  ) {
    List(
      "https://",
      "http:///bad",
      "file:///etc/passwd",
      "javascript:alert(1)",
      "https://foo@bar.com/",
      "https://foo\nbar",
      "https://foo:99999",
      "https://unsafe.invalid @example.org",
      "https://host/a\u202eb",
      "https://example.org/" + "x" * 10000,
      "https://example.org/" + "字" * 3000,
    ).foreach { bad =>
      assertEquals(WebUrl.parse(bad), None)
      val s = new Screen(12, 4, 0)
      s.write(label(bad, "bad"))
      assertEquals(s.link(0), None)
    }
    assert(WebUrl.parse("HTTPS://localhost:8080/a?b=c&d=e").isDefined)
    val disabled = new Screen(12, 4, 0, linksEnabled = false)
    disabled.write(label(url, "disabled"))
    assertEquals(disabled.link(0), None)
  }

  test("punctuation, balanced brackets, IPv6 and hard breaks in text links") {
    val s = new Screen(24, 6, 6)
    val uri = "https://example.org/a(b)?x=1&v=2#p"
    s.write(s"($uri).")
    assertEquals(s.link(0), None)
    assertEquals(s.link(1), Some(uri))
    val hover = s.at(1).get
    assert(
      !hover.preview && hover.covers(1, s.cell(1)) && hover.covers(
        27,
        s.cell(27),
      )
    )
    assertEquals(s.link(27), Some(uri))
    assertEquals(s.link(35), None)
    s.write("\u001b[2J\u001b[Hhttp://[::1]:8080/中文。\r\nhttps://new.example")
    assertEquals(s.link(18), Some("http://[::1]:8080/中文"))
    assertEquals(s.link(24), Some("https://new.example"))
    s.write("\u001b[2J\u001b[Hhttp://a.example/test/12\r\nnext")
    assertEquals(s.link(0), Some("http://a.example/test/12"))
    assertEquals(s.link(24), None)
  }

  test("URLs can cross the viewport and live-grid boundaries") {
    val s = new Screen(12, 3, 5)
    s.write(longUrl)
    assertEquals(s.page.history, 3)
    assertEquals(s.link(2), Some(longUrl))
    assert(s.page.scroll(2))
    assertEquals(s.link(30), Some(longUrl))
    val h = s.at(30).get
    assert(h.preview && h.covers(0, s.cell(0)) && h.covers(35, s.cell(35)))
    s.resize(24, 6)
    assertEquals(s.link(0), Some(longUrl))
    assertEquals(s.link(60), Some(longUrl))
    s.resize(14, 2)
    assertEquals(s.page.history, 3)
    assertEquals(s.link(17), Some(longUrl))
    assert(s.page.scroll(100))
    assertEquals(s.link(0), Some(longUrl))
    s.resize(18, 9)
    assertEquals(s.link(51), Some(longUrl))
    s.resize(12, 3)
    val current = "https://example.org/2"
    s.write("\r\n" + label("https://example.org/1", "label") + "\r\n")
    s.write((label(current, "other") + "\r\n") * 12)
    assertEquals(s.link(0), Some(current))
    s.write("\u001b[3J")
    assertEquals(s.link(0), Some(current))
  }

  test("reflow moves links with glyphs, including wrapped prefixes") {
    val s = new Screen(12, 5, 10)
    s.write("12345" + label(url, "abcdefghijklmnop") + "!")
    s.resize(8, 6)
    (4 until 22).foreach(i =>
      assertEquals(s.link(i), Option.when(i >= 5 && i <= 20)(url))
    )
    s.resize(30, 4)
    assertEquals(s.link(20), Some(url))
    assertEquals(s.link(21), None)
    s.resize(5, 2)
    assertEquals(s.link(2), Some(url))
    assertEquals(s.link(6), None)
    assert(s.page.scroll(100))
    assertEquals(s.link(4), None)
    assertEquals(s.link(5), Some(url))
    s.resize(28, 6)
    assertEquals(s.link(11), Some(url))
    assertEquals(s.link(21), None)
  }

  test("soft wraps skip padding before a wide glyph") {
    val s = new Screen(11, 3, 5)
    val uri = "https://a/中文"
    s.write(uri)
    assertEquals(s.link(0), Some(uri))
    assertEquals(s.link(12), Some(uri))
    assertEquals(s.link(10), None)
    s.resize(24, 6)
    assertEquals(s.link(0), Some(uri))
    assertEquals(s.link(13), Some(uri))
    s.resize(13, 6)
    assertEquals(s.link(0), Some(uri))
    assertEquals(s.link(12), None)
    assertEquals(s.link(14), Some(uri))
  }

  test(
    "changing wide-glyph padding cannot transfer OSC 8 to adjacent punctuation"
  ) {
    val s = new Screen(11, 3, 16)
    s.write("1234567890" + label(url, "中文abc") + "!")
    List(24, 13, 11, 3, 11, 20).foreach { width =>
      s.resize(width, 9)
      var hits = 0
      (0 until width * 9).foreach { i =>
        val c = s.cell(i)
        val wide = c.code == '中' || c.code == '文'
        val linked = wide || c.trailing || (c.code >= 'a' && c.code <= 'c')
        if (wide) assertEquals(c.width, 2)
        assertEquals(s.link(i), Option.when(linked)(url))
        if (linked) hits += 1
      }
      assertEquals(hits, 7)
    }
  }

  test("zero history evicts the oldest rows when shrinking") {
    val s = new Screen(8, 4, 0)
    s.write(
      label("https://old.example", "one") + "\r\ntwo\r\n" + label(
        url,
        "three",
      ) + "\r\nfour"
    )
    s.resize(8, 2)
    assertEquals(s.link(0), Some(url))
    assertEquals(s.link(8), None)
  }

  test("older history can be wider or narrower than the viewport") {
    val s = new Screen(19, 4, 30)
    s.write(longUrl + "\r\nother" * 16)
    s.resize(11, 3)
    assert(s.page.scroll(100) && s.page.visible(0).columns == 19)
    assertEquals(s.link(0), Some(longUrl))
    assertEquals(s.link(25), Some(longUrl))
    assert(s.at(25).exists(_.preview))
    s.resize(28, 4)
    s.page.scroll(100)
    assertEquals(s.link(0), Some(longUrl))
    assertEquals(s.link(28), Some(longUrl))
  }

  test("alternating width and height changes preserve a long URL") {
    val s = new Screen(24, 2, 200)
    s.write(longUrl)
    (0 until 65).foreach { i =>
      s.resize(6 + (i / 2 * 13) % 35, 2 + i * 5 % 13)
      s.page.scroll(200)
      assertEquals(s.link(0), Some(longUrl), s"iteration $i")
      s.page.scroll(-200)
    }
  }

  test("the hidden primary page reflows when resizing the alternate page") {
    val s = new Screen(18, 6, 30)
    s.write(label(url, "main screen label") + "\r\nsecond\r\nthird\r\nfourth")
    val alt = "https://alt.example"
    s.write("\u001b[?1049h\u001b[H" + label(alt, "alternate link"))
    s.resize(9, 7)
    assertEquals(s.link(10), Some(alt))
    s.resize(9, 3)
    assertEquals(s.link(2), Some(alt))
    s.write("\u001b[?1049l")
    assert(s.page.scroll(100) && s.cell(0).code == 'm')
    assertEquals(s.link(2), Some(url))
    assertEquals(s.link(14), Some(url))
    assertEquals(s.link(18), None)
  }
}
