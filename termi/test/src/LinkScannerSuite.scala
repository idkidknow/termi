package termi.vt

import scala.util.Random
import termi.config.Options

class LinkScannerSuite extends VtSuite {
  private val prefixes = Options.defaults.mouse.linkPrefixes
  private def scan(text: String) = LinkScanner.scan(text, prefixes)

  test("unconfigured schemes cannot mask a configured prefix") {
    val uri = "https://a.test/a(b(c))?next=https://b.test/"
    val text = s"URL:$uri INFO:[$uri] (@$uri) not_https://a.test/"
    assertEquals(scan(text).map(_.uri.value), Vector.fill(3)(uri))
    assertEquals(scan(s"not_$uri").map(_.uri.value), Vector("https://b.test/"))
    assertEquals(scan(s"($uri]").map(_.uri.value), Vector(uri))
    assertEquals(scan("https://a.test/([)]"), Vector.empty)
  }

  test("generated adjacent links have the exact annotated intervals") {
    for (seed <- 0 until 500) {
      val random = new Random(seed)
      def one(xs: String*) = xs(random.nextInt(xs.size))
      val line = new StringBuilder
      val expected = Vector.newBuilder[(Int, Int, String)]
      for (i <- 0 to random.nextInt(7)) {
        line.append(one("URL:", "制作的[文字](", "INFO:[", "「", " ", "<"))
        val depth = random.nextInt(6)
        val path = "(" * depth + one(
          "a",
          "中文",
          "🙂",
          "e\u0301",
          "%20",
          "1,2",
        ) + ")" * depth
        val uri = one(
          "HtTpS://a.test/",
          "http://[::1]:42/",
          "file:/tmp/",
          "ssh://me@host/",
        ) +
          path + one("", "?a=1&b=2", "?next=https://a.test/a(b)", "#section")
        val start = line.length
        line.append(uri)
        expected += ((start, line.length, uri))
        line.append(one(")", "].", "」", "。", "!? ", ">", " ,"))
      }
      val text = line.result()
      val found = scan(text)
      assertEquals(
        found.map(s => (s.start, s.end, s.uri.value)),
        expected.result(),
        s"$seed $text",
      )
      assertEquals(LinkScanner.scan(text, prefixes.reverse), found)
    }
  }

  test("arbitrary fragments produce ordered disjoint original substrings") {
    val parts = Vector(
      "https://",
      "http:",
      "x:",
      "mailto:",
      "a@",
      "_",
      "12",
      "b.test/",
      "(",
      ")",
      "[",
      "]",
      "{",
      "}",
      "%",
      "%0a",
      ".",
      ",",
      "!",
      ">",
      " ",
      "\n",
      "\u0000",
      "：",
      "中",
      "\u0301",
      "🚲",
      "\u202e",
      "\u00a0",
      "?",
      "&",
      "//",
    )
    for (seed <- 0 until 1000) {
      val random = new Random(0x8170 + seed)
      val text = Vector
        .fill(random.nextInt(100))(parts(random.nextInt(parts.size)))
        .mkString
      val found = scan(text)
      var previous = 0
      found.foreach { span =>
        assert(
          previous <= span.start && span.start < span.end && span.end <= text.length,
          s"$seed $text",
        )
        assertEquals(text.substring(span.start, span.end), span.uri.value)
        assertEquals(LinkUri.parse(span.uri.value), Some(span.uri))
        previous = span.end
      }
      assertEquals(scan(text), found)
    }
  }

  test("cell targets agree with annotations after reflow in any query order") {
    val first = "https://a.test/中文e\u0301🙂(x)"
    val last = "file:///tmp/文%20a"
    val explicit = "urn:test:label"
    val input = s"URL:\u001b[31m$first\u001b[0m" +
      s"\u001b]8;;$explicit\u0007中https://ignored/\u001b]8;;\u0007" +
      s"\u001b[32m$last\u001b[0m。\u001b[8mhttps://hidden/\u001b[0m"
    for (seed <- 0 until 80) {
      val random = new Random(0x8180 + seed)
      val s = new Screen(4 + random.nextInt(50), 32, 40)
      s.split(input)
      for (_ <- 0 until 4) {
        val page = s.page
        val line = LinkSnapshot.capture(page, 0)
        val links = line.scan(prefixes)
        assertEquals(
          links.links.map(_.uri.value),
          Vector(first, last),
          s"$seed ${page.cols}",
        )
        val order = random.shuffle(line.range.toVector)
        order.foreach { i =>
          val c = if (s.cell(i).trailing) s.cell(i - 1) else s.cell(i)
          val expected =
            if (c.blank) None
            else if (c.link.nonEmpty) Some(explicit)
            else
              c.style.fg match {
                case Color.Indexed(1) => Some(first)
                case Color.Indexed(2) => Some(last)
                case _ => None
              }
          val hit = Hover.at(page, i, links)
          assertEquals(hit.map(_.uri.value), expected, s"$seed ${page.cols} $i")
          val covered = links.links.filter(_.covers(i, s.cell(i)))
          assertEquals(
            covered.map(_.uri.value),
            expected.filterNot(_ == explicit).toVector,
          )
        }
        assertEquals(
          LinkSnapshot.capture(page, order.head).scan(prefixes).links,
          links.links,
        )
        s.resize(4 + random.nextInt(50), 32)
      }
    }
  }

  test("snapshot survives overwrite and excludes hard breaks") {
    val s = new Screen(12, 5, 4)
    s.write("https://a.test/\r\nhttps://b.test/")
    val line = LinkSnapshot.capture(s.page, 2)
    s.write("\u001b[2J\u001b[Hhttps://new.test/")
    assertEquals(
      line.scan(prefixes).links.map(_.uri.value),
      Vector("https://a.test/"),
    )
    assertEquals(s.link(2), Some("https://new.test/"))
  }

  test("limits discard whole candidates and allow recovery at separators") {
    val prefix = "https://a/"
    val full = prefix + "x" * (LinkUri.maxBytes - prefix.length)
    val deep =
      prefix + "(" * LinkScanner.maxDepth + "a" + ")" * LinkScanner.maxDepth
    val next = "https://next.test/"
    assertEquals(scan(full).map(_.uri.value), Vector(full))
    assertEquals(scan(full + ".").map(_.uri.value), Vector(full))
    assertEquals(scan(s"(${full}x)($next)").map(_.uri.value), Vector(next))
    assertEquals(scan(deep).map(_.uri.value), Vector(deep))
    for (
      bad <- List(
        full + "x",
        prefix + "文" * 3000,
        prefix + "(" * (LinkScanner.maxDepth + 1),
      )
    ) {
      assertEquals(
        scan(s"$bad?next=https://inside.test/ $next").map(_.uri.value),
        Vector(next),
      )
    }
    val s = new Screen(128, 4, 512)
    s.write("x" * LinkSnapshot.maxCells + " " + next + "\r\n" + next)
    assertEquals(s.link(2 * 128 + 2), None)
    assertEquals(s.link(3 * 128 + 1), Some(next))
  }
}
