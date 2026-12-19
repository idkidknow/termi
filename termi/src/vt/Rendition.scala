package termi.vt

// Consume malformed RGB operands as a unit to avoid setting unrelated attributes.
private[vt] object Rendition {

  def describe(pen: Style): String = {
    val codes = List.newBuilder[String]
    def color(value: Color, base: Int, extended: Int): Unit = value match {
      case Color.Default => ()
      case Color.Indexed(n) if n < 8 && extended != 58 =>
        codes += (base + n).toString
      case Color.Indexed(n) if n < 16 && extended != 58 =>
        codes += (base + 60 + n - 8).toString
      case Color.Indexed(n) => codes += s"$extended:5:$n"
      case Color.Rgb(rgb) =>
        codes += s"$extended:2:${rgb >>> 16}:${(rgb >>> 8) & 255}:${rgb & 255}"
    }
    codes += "0"
    if (pen.bold) codes += "1"
    if (pen.faint) codes += "2"
    if (pen.italic) codes += "3"
    pen.underline match {
      case Underline.Off => ()
      case Underline.Single => codes += "4"
      case line => codes += "4:" + line.ordinal
    }
    if (pen.reverse) codes += "7"
    if (pen.conceal) codes += "8"
    if (pen.strike) codes += "9"
    color(pen.fg, 30, 38)
    color(pen.bg, 40, 48)
    color(pen.underlineColor, 0, 58)
    codes.result().mkString(";") + "m"
  }

  def apply(initial: Style, sequence: Sequence): Style = {
    val codes = sequence.args
    var pen = initial
    var i = 0
    def read(default: Int = -1): Int = {
      if (i == codes.length) default
      else {
        val code = codes(i)
        i += 1
        code
      }
    }
    def byte(n: Int) = n >= 0 && n <= 255
    def colored(code: Int, color: Color): Style = code match {
      case 38 => pen.copy(fg = color)
      case 48 => pen.copy(bg = color)
      case 58 => pen.copy(underlineColor = color)
    }
    def indexed(code: Int, n: Int): Style =
      if (byte(n)) colored(code, Color.Indexed(n)) else pen
    def rgb(code: Int, r: Int, g: Int, b: Int): Style =
      if (byte(r) && byte(g) && byte(b))
        colored(code, Color.Rgb((r << 16) | (g << 8) | b))
      else pen

    while (i < codes.length) {
      pen = read() match {
        case -1 =>
          sequence.subparameters(i - 1) match {
            case Array(4, n) if n <= 5 =>
              pen.copy(underline = Underline.fromOrdinal(n))
            case Array(code @ (38 | 48 | 58), 5, n) => indexed(code, n)
            case Array(code @ (38 | 48 | 58), 2, r, g, b) => rgb(code, r, g, b)
            // ISO 8613 permits a colour-space slot before r:g:b.
            case Array(code @ (38 | 48 | 58), 2, _, r, g, b) =>
              rgb(code, r, g, b)
            case _ => pen
          }
        case 0 => Style.default
        case 1 => pen.copy(bold = true)
        case 2 => pen.copy(faint = true)
        case 3 => pen.copy(italic = true)
        case 4 => pen.copy(underline = Underline.Single)
        case 21 => pen.copy(underline = Underline.Double)
        case 7 => pen.copy(reverse = true)
        case 8 => pen.copy(conceal = true)
        case 9 => pen.copy(strike = true)
        case 22 => pen.copy(bold = false, faint = false)
        case 23 => pen.copy(italic = false)
        case 24 => pen.copy(underline = Underline.Off)
        case 27 => pen.copy(reverse = false)
        case 28 => pen.copy(conceal = false)
        case 29 => pen.copy(strike = false)
        case n if 30 <= n && n <= 37 => pen.copy(fg = Color.Indexed(n - 30))
        case n if 40 <= n && n <= 47 => pen.copy(bg = Color.Indexed(n - 40))
        case n if 90 <= n && n <= 97 => pen.copy(fg = Color.Indexed(n - 90 + 8))
        case n if 100 <= n && n <= 107 =>
          pen.copy(bg = Color.Indexed(n - 100 + 8))
        case code @ (38 | 48 | 58) =>
          read() match {
            case 5 => indexed(code, read())
            case 2 => rgb(code, read(), read(), read())
            case _ => pen
          }
        case 59 => pen.copy(underlineColor = Color.Default)
        case 39 => pen.copy(fg = Color.Default)
        case 49 => pen.copy(bg = Color.Default)
        case _ => pen
      }
    }
    pen
  }
}
