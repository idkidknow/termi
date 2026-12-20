package termi.vt

enum CursorShape {
  case Hidden, Block, Underline, Beam, Hollow
}

/** Ordinals match the SGR 4:n subparameter. */
enum Underline {
  case Off, Single, Double, Curly, Dotted, Dashed
}

enum FontStyle(val bold: Boolean, val italic: Boolean) {
  case Regular extends FontStyle(false, false)
  case Bold extends FontStyle(true, false)
  case Italic extends FontStyle(false, true)
  case BoldItalic extends FontStyle(true, true)
}

enum Color {
  case Default
  case Indexed(index: Int)
  case Rgb(value: Int)

  def resolve(default: Int, palette: Array[Int]): Int = this match {
    case Default => default
    case Indexed(index) => palette(index)
    case Rgb(value) => value
  }
}

object Color {
  def isDark(rgb: Int): Boolean =
    (rgb >> 16) * 299 + ((rgb >> 8) & 255) * 587 + (rgb & 255) * 114 < 128000

  def palette(ansi: Array[Int]): Array[Int] = {
    def level(n: Int) = if (n == 0) 0 else n * 40 + 55
    Array.tabulate(256) { index =>
      if (index < 16) ansi(index)
      else if (index >= 232) (8 + 10 * (index - 232)) * 0x010101
      else {
        val i = index - 16
        (level(i / 36) << 16) | (level(i / 6 % 6) << 8) | level(i % 6)
      }
    }
  }
}

final case class Style(
    fg: Color = Color.Default,
    bg: Color = Color.Default,
    bold: Boolean = false,
    faint: Boolean = false,
    italic: Boolean = false,
    underline: Underline = Underline.Off,
    underlineColor: Color = Color.Default,
    reverse: Boolean = false,
    conceal: Boolean = false,
    strike: Boolean = false,
) {
  def fontStyle: FontStyle = (bold, italic) match {
    case (false, false) => FontStyle.Regular
    case (true, false) => FontStyle.Bold
    case (false, true) => FontStyle.Italic
    case (true, true) => FontStyle.BoldItalic
  }
}

object Style {
  val default = Style()
}

final case class Cell(
    code: Int,
    width: Int = 1,
    style: Style = Style.default,
    link: Option[Link] = None,
    combining: Vector[Int] = Vector.empty,
    protectedText: Boolean = false,
) {
  def blank: Boolean = code == 0
  def trailing: Boolean = width == 0
  private[vt] def extend(cp: Int, columns: Int): Cell =
    copy(width = columns, combining = combining :+ cp)
  def appendTo(out: java.lang.StringBuilder): Unit = {
    out.appendCodePoint(code)
    combining.foreach(out.appendCodePoint)
  }
}

object Cell {
  val empty = Cell(0)
  val tail = Cell(0, 0)
  private val ascii = Array.tabulate(128)(cp => Cell(cp))

  // Reverse screen mode can expose the foreground of a previously erased cell.
  def erased(fg: Color, bg: Color): Cell =
    if (fg == Color.Default && bg == Color.Default) empty
    else Cell(0, style = Style(fg = fg, bg = bg))

  def glyph(
      cp: Int,
      width: Int,
      style: Style,
      link: Option[Link],
      protectedText: Boolean = false,
  ): Cell =
    if (cp < 128 && (style eq Style.default) && link.isEmpty && !protectedText)
      ascii(cp)
    else Cell(cp, width, style, link, protectedText = protectedText)
}
