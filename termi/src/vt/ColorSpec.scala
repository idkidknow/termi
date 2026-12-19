package termi.vt

private[vt] object ColorSpec {
  private def hex(s: String): Option[Int] =
    if (
      s.isEmpty || s.length > 4 || !s.forall(c =>
        (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
      )
    ) None
    else {
      val max = (1 << (s.length * 4)) - 1
      Some((Integer.parseInt(s, 16) * 255 + max / 2) / max)
    }

  private def intensity(s: String): Option[Int] =
    if (s.length > 32 || !s.forall(c => c == '.' || (c >= '0' && c <= '9')))
      None
    else
      s.toDoubleOption
        .filter(n => n >= 0 && n <= 1)
        .map(n => (n * 255).round.toInt)

  private def channels(
      r: String,
      g: String,
      b: String,
      parse: String => Option[Int],
  ): Option[Int] =
    for {
      red <- parse(r)
      green <- parse(g)
      blue <- parse(b)
    } yield (red << 16) | (green << 8) | blue

  def parse(value: String): Option[Int] = {
    if (value.startsWith("#")) {
      val s = value.tail
      val n = s.length / 3
      if (s.length != n * 3 || n < 1 || n > 4) None
      else channels(s.take(n), s.substring(n, n * 2), s.drop(2 * n), hex)
    } else if (value.startsWith("rgb:") || value.startsWith("rgbi:")) {
      val decimal = value.charAt(3) == 'i'
      value.drop(if (decimal) 5 else 4).split("/", -1) match {
        case Array(r, g, b) =>
          channels(r, g, b, if (decimal) intensity else hex)
        case _ => None
      }
    } else if (value.isEmpty || value.length > 64) None
    else NamedColors.get(value)
  }
}
