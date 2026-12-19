package termi.graphics

import scala.collection.mutable
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.bindings.Fcft.*
import termi.vt.FontStyle

/** Each fcft text run owns its rasters. Borrow them only during the synchronous
 *  draw.
 */
private[graphics] final class TextRuns(
    width: Int,
    spacing: Int,
    single: (FontStyle, Int) => Option[Glyph],
) {
  private final class Run(
      val native: TextRun,
      val glyphs: Array[Glyph],
      val positions: Array[Int],
  ) {
    // Conservative estimate for glyph records and up to four bytes per pixel.
    val bytes: Long =
      glyphs.foldLeft(0L)((sum, g) => sum + 256 + 4L * g.width * g.height)
    def close(): Unit = fcft_text_run_destroy(native)
  }

  private val cache = mutable.LinkedHashMap.empty[(FontStyle, String), Run]
  private val budget = 8L * 1024 * 1024
  private var used = 0L
  // Eviction can recycle raster addresses while the atlas still has the old pixels.
  private var nextId = -1L

  def close(): Unit = {
    cache.valuesIterator.foreach(_.close())
    cache.clear()
    used = 0L
  }

  def draw(style: FontStyle, text: String, font: => Face)(
      emit: (Glyph, Int) => Unit
  ): Boolean = {
    val key = (style, text)
    val found = cache.remove(key)
    val run = found.orElse(shape(font, style, text)) match {
      case Some(run) => run
      case None => return false
    }
    if (found.isEmpty) used += run.bytes
    cache(key) = run
    try {
      var i = 0
      while (i < run.glyphs.length) {
        emit(run.glyphs(i), run.positions(i))
        i += 1
      }
      true
    } finally {
      while (cache.size > 512 || used > budget) {
        val (old, entry) = cache.head
        cache.remove(old)
        used -= entry.bytes
        entry.close()
      }
    }
  }

  private def shape(font: Face, style: FontStyle, text: String): Option[Run] = {
    // Printable ASCII gives a one-to-one mapping from code points to columns.
    val codes = Array.tabulate(text.length)(i => text.charAt(i).toInt)
    val raw = fcft_rasterize_text_run_utf32(
      font,
      codes.length.toUSize,
      codes.at(0),
      Fonts.Grayscale,
    )
    if (raw == null) return None
    var retained = false
    try {
      val count = raw._3.toInt
      val clusters = raw._2
      if (count <= 0 || clusters(0) != 0) return None
      var i = 1
      while (i < count) {
        if (clusters(i) < clusters(i - 1) || clusters(i) >= text.length)
          return None
        i += 1
      }
      val glyphs = Array.tabulate(count) { i =>
        val glyph = new Glyph(raw._1.apply(i), nextId)
        nextId -= 1
        glyph
      }
      val positions = place(glyphs, clusters, codes, style)
      val run = new Run(raw, glyphs, positions)
      retained = true
      Some(run)
    } finally if (!retained) fcft_text_run_destroy(raw)
  }

  // Some fonts emit advancing placeholders followed by a glyph extending left over them.
  private def place(
      glyphs: Array[Glyph],
      clusters: Ptr[Int],
      codes: Array[Int],
      style: FontStyle,
  ): Array[Int] = {
    // Fira Code arrows span two touching substitutions. The rounded grid pitch can split them.
    def substituted(index: Int): Boolean = {
      val glyph = glyphs(index)
      single(style, codes(clusters(index))).exists { normal =>
        glyph.left != normal.left || glyph.width != normal.width
      }
    }
    def connected(index: Int): Boolean = {
      val left = glyphs(index - 1)
      val right = glyphs(index)
      right.width > 0 && left.left + left.width >= left.advance && right.left <= 0 &&
      substituted(index - 1) && substituted(index)
    }

    val positions = new Array[Int](glyphs.length)
    var i = 0
    while (i < glyphs.length) {
      val first = i
      val col = clusters(i)
      var advance = 0
      var visible = false
      while (
        i < glyphs.length && (!visible || clusters(i) == clusters(
          i - 1
        ) || connected(i))
      ) {
        val glyph = glyphs(i)
        positions(i) = advance
        advance += glyph.advance
        if (glyph.image != null && glyph.width > 0 && glyph.height > 0)
          visible = true
        i += 1
      }
      val next = if (i < glyphs.length) clusters(i) else codes.length
      val span = next - col
      val inset = if (span == 1) spacing / 2 else (width * span - advance) / 2
      var j = first
      while (j < i) {
        positions(j) += col * width + inset
        j += 1
      }
    }
    positions
  }
}
