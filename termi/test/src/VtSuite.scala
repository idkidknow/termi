package termi.vt

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.libc.locale
import scala.scalanative.unsafe.*

abstract class VtSuite extends munit.FunSuite {
  override def beforeAll(): Unit =
    assert(locale.setlocale(locale.LC_CTYPE, c"C.UTF-8") != null)

  extension (s: Screen) {
    def write(text: String): Unit = {
      val bytes = text.getBytes(UTF_8)
      s.feed(bytes, bytes.length)
    }

    def split(text: String): Unit =
      text.getBytes(UTF_8).foreach(b => s.feed(Array(b), 1))

    def drain(): String = new String(drainBytes(), UTF_8)

    def drainBytes(): Array[Byte] = {
      val stream = new java.io.ByteArrayOutputStream
      assert(s.output.flush { (bytes, start, count) =>
        stream.write(bytes, start, count)
        count
      })
      stream.toByteArray
    }

    def cell(index: Int): Cell =
      s.page.visible(index / s.page.cols)(index % s.page.cols)

    def at(
        index: Int,
        prefixes: List[String] =
          termi.config.Options.defaults.mouse.linkPrefixes,
    ): Option[Hover] = {
      val links =
        if (Hover.automatic(s.page, index))
          LinkSnapshot.capture(s.page, index).scan(prefixes)
        else LinkIndex.empty
      Hover.at(s.page, index, links)
    }
    def link(index: Int): Option[String] = at(index).map(_.uri.value)
  }
}
