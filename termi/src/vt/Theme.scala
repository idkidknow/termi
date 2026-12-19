package termi.vt

import termi.config.Colors

/** Synchronized frames retain old palettes. Publish changes by replacement. */
private[vt] final class Theme(initial: Colors, output: Output) {
  private var configured = initial
  private var base = initial.copy(palette = Color.palette(initial.palette))
  private var live = base
  private var defaults = Map.empty[Int, Int]
  private var indexed = Map.empty[Int, Int]
  var subscribed = false

  def current: Colors = live

  def configure(next: Colors): Unit = {
    if (configured.sameAs(next)) return
    val changed = configured.foreground != next.foreground ||
      configured.background != next.background ||
      !configured.palette.sameElements(next.palette)
    configured = next
    base = next.copy(palette = Color.palette(next.palette))
    live = base
    applyDefaults()
    applyPalette()
    if (changed && subscribed) report()
  }

  def reset(): Unit = {
    defaults = Map.empty
    indexed = Map.empty
    live = base
  }

  def report(): Unit = {
    val bg = configured.background
    val luma = (bg >> 16) * 299 + ((bg >> 8) & 255) * 587 + (bg & 255) * 114
    output.send(if (luma < 128000) "\u001b[?997;1n" else "\u001b[?997;2n")
  }

  private def applyDefaults(): Unit =
    live = live.copy(
      foreground = defaults.getOrElse(10, base.foreground),
      background = defaults.getOrElse(11, base.background),
      cursor = defaults.getOrElse(12, base.cursor),
    )

  private def applyPalette(): Unit = {
    val table =
      if (indexed.isEmpty) base.palette
      else {
        val entries = base.palette.clone()
        indexed.foreach((i, color) => entries(i) = color)
        entries
      }
    live = live.copy(palette = table)
  }

  private def send(which: String, rgb: Int, terminator: String): Unit = {
    def part(shift: Int): String = f"${((rgb >>> shift) & 255) * 257}%04x"
    output.send(
      s"\u001b]$which;rgb:${part(16)}/${part(8)}/${part(0)}$terminator"
    )
  }

  private def index(s: String): Option[Int] =
    if (s.isEmpty || !s.forall(c => c >= '0' && c <= '9')) None
    else s.toIntOption.filter(i => i < 256)

  private def entries(body: String, terminator: String): Unit = {
    val before = indexed
    body.split(";", -1).grouped(2).foreach {
      case Array(key, value) =>
        index(key).foreach { i =>
          // A query may refer to an earlier write in this same OSC.
          if (value == "?")
            send(s"4;$i", indexed.getOrElse(i, base.palette(i)), terminator)
          else
            ColorSpec
              .parse(value)
              .foreach(rgb => indexed = indexed.updated(i, rgb))
        }
      case _ => ()
    }
    if (indexed ne before) applyPalette()
  }

  private def property(which: Int, value: String, terminator: String): Unit = {
    if (value == "?") {
      val rgb = which match {
        case 10 => live.foreground
        case 11 => live.background
        case _ => live.cursor
      }
      send(which.toString, rgb, terminator)
    } else
      ColorSpec.parse(value).foreach { rgb =>
        defaults = defaults.updated(which, rgb)
        applyDefaults()
      }
  }

  def osc(which: String, body: String, terminator: String): Unit = which match {
    case "4" => entries(body, terminator)
    case "104" =>
      if (body.isEmpty) indexed = Map.empty
      else body.split(';').foreach(key => index(key).foreach(i => indexed -= i))
      applyPalette()
    case "10" | "11" | "12" =>
      val first = which.toInt
      body.split(";", -1).iterator.take(13 - first).zipWithIndex.foreach {
        (value, i) => property(first + i, value, terminator)
      }
    case "110" | "111" | "112" if body.isEmpty =>
      defaults -= (which.toInt - 100)
      applyDefaults()
    case _ => ()
  }
}
