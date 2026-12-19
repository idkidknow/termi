package termi.graphics

import cats.effect.{IO, Resource}
import scala.collection.mutable
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.{Platform, Window}
import termi.bindings.Fcft.*
import termi.bindings.Pixman
import termi.config.FontOptions
import termi.vt.FontStyle

/** Borrowed from fcft until the font or text run is released. */
private[graphics] final class Glyph(raster: Raster, runId: Long = 0L) {
  val id = if (runId == 0L) raster.toLong else runId
  val image: Pixman.Image = raster._4
  val left = raster._5
  val top = raster._6
  val width = raster._7
  val height = raster._8
  val advance = raster._9
  val colored = raster._11
}

final class Fonts private (
    options: FontOptions,
    px: Int,
    regular: Face,
    val letterSpacing: Int,
    lineSpacing: Int,
) {
  import Fonts.*

  private val styles = mutable.Map.empty[FontStyle, Option[Face]]
  private val singles = mutable.LongMap.empty[Option[Glyph]]
  private val capabilities = fcft_capabilities()
  private val shaping = (capabilities & 1) != 0
  private val em = fcft_rasterize_char_utf32(regular, 'M', Grayscale)
  private val advance = if (em != null && em._9 > 0) em._9 else regular._5
  private val ascent = regular._4
  private val descent = regular._3

  val width = advance + letterSpacing
  val height = regular._2.max(ascent + descent) + lineSpacing
  val baseline = ascent + (height - ascent - descent) / 2

  private val runs = Option.when(options.ligatures && (capabilities & 2) != 0)(
    new TextRuns(width, letterSpacing, single)
  )
  private[graphics] def ligatures: Boolean = runs.nonEmpty

  private def face(style: FontStyle): Face = {
    def resolve(family: Option[String]) =
      styles
        .getOrElseUpdate(
          style,
          Option(load(family.getOrElse(options.family), px, style)),
        )
        .getOrElse(regular)

    style match {
      case FontStyle.Regular => regular
      case FontStyle.Bold => resolve(options.bold)
      case FontStyle.Italic => resolve(options.italic)
      case FontStyle.BoldItalic => resolve(options.boldItalic)
    }
  }

  private def single(style: FontStyle, cp: Int): Option[Glyph] = {
    val key = (style.ordinal.toLong << 32) | cp.toLong
    singles.getOrElseUpdate(
      key, {
        val font = face(style)
        val raw = fcft_rasterize_char_utf32(font, cp, Grayscale)
        val glyph =
          if (raw != null) raw
          else fcft_rasterize_char_utf32(font, 0xfffd, Grayscale)
        Option(glyph).map(new Glyph(_))
      },
    )
  }

  private[graphics] def draw(
      target: Canvas,
      style: FontStyle,
      cp: Int,
      combining: Vector[Int],
      x: Int,
      y: Int,
      color: Int,
      columns: Int = 1,
  ): Unit = {
    if (combining.nonEmpty && shaping) {
      val text = (cp +: combining).toArray
      val cluster = fcft_rasterize_grapheme_utf32(
        face(style),
        text.length.toUSize,
        text.at(0),
        Grayscale,
      )
      if (cluster != null) {
        // Separate fallback glyphs in a ZWJ sequence must fit the original cells.
        val start = x - columns * letterSpacing / 2
        var offset = x
        var i = 0
        while (i < cluster._2.toInt) {
          val glyph = new Glyph(cluster._3.apply(i))
          target.glyph(
            glyph,
            offset,
            y,
            color,
            baseline,
            start,
            start + columns * width,
          )
          offset += glyph.advance
          i += 1
        }
        return
      }
    }
    single(style, cp).foreach(
      target.glyph(_, x, y, color, baseline)
    )
  }

  private[graphics] def drawRun(
      target: Canvas,
      style: FontStyle,
      text: String,
      x: Int,
      y: Int,
      color: Int,
  ): Unit = {
    val drawn =
      runs.exists(_.draw(style, text, face(style)) { (glyph, offset) =>
        target.glyph(glyph, x + offset, y, color, baseline)
      })
    if (!drawn) {
      var i = 0
      while (i < text.length) {
        draw(
          target,
          style,
          text.charAt(i),
          Vector.empty,
          x + i * width + letterSpacing / 2,
          y,
          color,
        )
        i += 1
      }
    }
  }

  private def closeStyles(): Unit = {
    runs.foreach(_.close())
    styles.valuesIterator.flatten.foreach(fcft_destroy)
  }
}

object Fonts {
  private[graphics] val Grayscale = 1

  def library: Resource[IO, Unit] =
    Resource.make(IO.blocking {
      Platform.check(
        FcInit() != 0 && fcft_init(0, false, 1),
        "fcft init failed",
      )
    })(_ => IO(fcft_fini()))

  private def load(name: String, px: Int, style: FontStyle): Face = Zone {
    val bold = if (style.bold) ":weight=bold" else ""
    val italic = if (style.italic) ":slant=italic" else ""
    val names = stackalloc[CString]()
    !names = toCString(name)
    fcft_from_name(1.toUSize, names, toCString(s"pixelsize=$px$bold$italic"))
  }

  def open(
      options: FontOptions,
      px: Int,
      scale: Int = 120,
  ): Resource[IO, Fonts] = for {
    face <- Resource.make(IO.blocking {
      Platform.handle(
        load(options.family, px, FontStyle.Regular),
        "unable to load fonts",
      )
    })(font => IO(fcft_destroy(font)))
    fonts <- Resource.make(IO.blocking {
      new Fonts(
        options,
        px,
        face,
        Window.pixels(options.letterSpacing, scale),
        Window.pixels(options.lineSpacing, scale),
      )
    })(fonts => IO(fonts.closeStyles()))
    _ <- Resource.eval(
      IO(
        Platform.check(
          fonts.width > 0 && fonts.height > 0,
          "invalid font metrics",
        )
      )
    )
  } yield fonts
}
