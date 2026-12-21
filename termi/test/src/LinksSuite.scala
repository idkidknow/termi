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

  test("default prefixes cover common hierarchical and opaque URIs") {
    List(
      "file:///tmp/a%20b.txt",
      "file:/tmp/中文",
      "file://host/path",
      "ftp://example.org:21/pub/file",
      "ssh://alice@[::1]:2222",
      "sftp://user@example.org/path",
      "ftps://example.org/",
      "HTTPS://example.org/",
      "mailto:me+tag@example.org?subject=a%20b&body=hi",
      "tel:12345",
      "magnet:?xt=urn:btih:abc&dn=demo",
    ).foreach { uri =>
      val s = new Screen(8, 12, 0)
      s.split(s"($uri).\r\n" + label(uri, "中文"))
      val width = Grapheme.cells(uri).map(_.width).sum
      assertEquals(s.link(0), None, uri)
      (1 to width).foreach(i => assertEquals(s.link(i), Some(uri), s"$uri: $i"))
      assertEquals(s.link(width + 1), None, uri)
      val start = s.page.y * s.page.cols
      assertEquals(s.link(start + 1), Some(uri), uri)
      assert(s.at(start).exists(_.preview), uri)
    }
  }

  test("OSC 8 accepts absolute URIs independently of automatic prefixes") {
    List(
      "git+ssh://git@example.org/repo",
      "ssh://user:password@host",
      "https://foo@bar.com/",
      "urn:isbn:9780000000000",
      "vscode://file/tmp/Main.scala:10:4",
      "vscode-remote://ssh-remote+host/home/project",
      "My.App-v2+test:open/文?x=1;y=2#anchor",
      "JavaScript:alert(1)",
      "vbscript:msgbox(1)",
      "data:text/plain,hello",
    ).foreach { uri =>
      val s = new Screen(16, 3, 0)
      s.split(label(uri, "中文"))
      assertEquals(s.at(1, Nil).map(_.uri.value), Some(uri), uri)
      assertEquals(s.link(2), Some(uri), uri)
    }
  }

  test("custom prefixes replace defaults and match across soft wraps") {
    val s = new Screen(7, 10, 0)
    val uri = "My.App-v2+test://host/Open?q=1"
    s.write(s"($uri).\r\n")
    val web = s.page.cursor
    s.write(url)
    def at(i: Int, prefixes: String*) =
      s.at(i, prefixes.toList).map(_.uri.value)
    assertEquals(s.link(1), None)
    assertEquals(s.link(web), Some(url))
    assertEquals(at(web), None)
    assertEquals(at(web, "my.app-v2+test:"), None)
    assertEquals(at(1, "my.app-v2+test://host/open"), None)
    for (i <- 1 to uri.length)
      assertEquals(at(i, "MY.APP-v2+test://host/Open"), Some(uri))
    assertEquals(at(1, "my.app-v2+test:"), Some(uri))
  }

  test("plain text distinguishes URI boundaries from diagnostics and names") {
    List(
      "Main.scala:42:7",
      "localhost:8080",
      "std::vector",
      "key:value",
      "unknown://example.org/",
      "not_https://example.org/",
      "1bad://host",
      "not_a_scheme:thing",
      "name:",
      "http:missing-host",
      "javascript:alert(1)",
    ).foreach { text =>
      val s = new Screen(32, 2, 0)
      s.write(text)
      text.indices.foreach(i => assertEquals(s.link(i), None, text))
    }
    val s = new Screen(40, 3, 0)
    s.write("link=custom:open\r\n" + label("app.v2:42", "go"))
    assertEquals(s.link(4), None)
    assertEquals(s.link(5), None)
    assertEquals(
      s.at(5, List("custom:")).map(_.uri.value),
      Some("custom:open"),
    )
    assertEquals(s.link(40), Some("app.v2:42"))
  }

  test("relative or malformed targets and oversized OSCs never activate") {
    List(
      "",
      "/tmp/path",
      "relative/path",
      "//example.org/path",
      "mailto:",
      "1bad:example",
      "not_a_scheme:example",
      "-option:example",
      "a://",
      "custom:with space",
      "custom:with\\backslash",
      "file:///tmp/bad%2",
      "file:///tmp/bad%zz",
      "ssh://host:bad",
      "ssh://user@@host",
      "custom://[bad-ip]/path",
      "https://",
      "https://foo\nbar",
      "https://foo:99999",
      "https://unsafe.invalid @example.org",
      "https://host/a\u202eb",
      "https://example.org/" + "x" * 10000,
      "https://example.org/" + "字" * 3000,
    ).foreach { bad =>
      assertEquals(LinkUri.parse(bad), None, bad)
      val s = new Screen(12, 4, 0)
      s.write(label(bad, "bad"))
      assertEquals(s.link(0), None)
    }
    assert(LinkUri.parse("HTTPS://localhost:8080/a?b=c&d=e").isDefined)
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

  test("adjacent Markdown links without spaces have independent targets") {
    val first = "https://en.wikipedia.org/wiki/Large_language_model"
    val second = "https://en.wikipedia.org/wiki/AI_slop"
    for (cols <- List(120, 23)) {
      val s = new Screen(cols, 8, 0)
      s.write(s"[a]($first)制作的[b](")
      val start = s.page.cursor
      s.write(s"$second)")
      assertEquals(s.link(4), Some(first))
      assertEquals(s.link(4 + first.length), None)
      assertEquals(s.link(start - 1), None)
      second.indices.foreach(i => assertEquals(s.link(start + i), Some(second)))
      assertEquals(s.link(start + second.length), None)
    }
  }

  test("a nested URL after balanced brackets stays part of the outer URL") {
    val uri = "https://[::1]/a(b)?next=https://example.org/"
    val s = new Screen(18, 4, 0)
    s.write(uri)
    assertEquals(s.link(uri.length - 1), Some(uri))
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
