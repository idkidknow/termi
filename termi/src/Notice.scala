package termi

import cats.effect.IO
import termi.vt.{Cell, Grapheme}

private[termi] final case class Notice(
    source: Notice.Source,
    title: String,
    detail: String,
) {
  def log: IO[Notice] =
    IO.blocking(System.err.println(s"termi: $title: $detail")).as(this)

  def layout(cols: Int, rows: Int): Notice.Banner = {
    val margin = if (cols >= 12) 1 else 0
    val close = if (cols >= 12) " [x]" else ""
    val width = cols - 2 * margin
    val limit = (rows / 2).max(1).min(5)
    val heading = s"termi: $title"
    val lines = Vector.newBuilder[Vector[Cell]]
    var row = 0
    // Give the actual diagnostic priority in very small windows.
    if (limit > 1 && heading.length <= width - close.length) {
      lines += Grapheme.cells(heading).toVector
      row += 1
    }
    val cells = Grapheme
      .cells(detail.map(c => if (Character.isISOControl(c)) ' ' else c))
      .buffered
    while (cells.hasNext && row < limit) {
      val line = Vector.newBuilder[Cell]
      var remaining = if (row == 0) width - close.length else width
      while (cells.hasNext && cells.head.width <= remaining) {
        val cell = cells.next()
        if (row == limit - 1 && cell.width == remaining && cells.hasNext) {
          line += Cell(0x2026)
          remaining = 0
        } else {
          line += cell
          remaining -= cell.width
        }
      }
      if (cells.hasNext && remaining > 0 && row == limit - 1)
        line += Cell(0x2026)
      lines += line.result()
      row += 1
    }
    Notice.Banner(lines.result(), margin, Grapheme.cells(close).toVector)
  }
}

private[termi] object Notice {
  enum Source {
    case Config, Watch, Link
  }

  final case class Banner(
      lines: Vector[Vector[Cell]],
      margin: Int,
      close: Vector[Cell],
  ) {
    def row(rows: Int, cursor: Int): Int = {
      val bottom = rows - lines.size
      if (cursor >= bottom) 0 else bottom
    }
  }

  private def reason(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.toString)

  def fallback(error: Throwable): Notice =
    Notice(Source.Config, "Using built-in defaults", reason(error))

  def reload(error: Throwable): Notice =
    Notice(
      Source.Config,
      "Configuration reload failed. Keeping current settings",
      reason(error),
    )

  def watch(error: Throwable): Notice =
    Notice(Source.Watch, "Cannot watch configuration", reason(error))

  def link(error: Throwable): Notice =
    Notice(Source.Link, "Cannot open link", reason(error))

  def linkExit(status: Int): Notice = {
    val detail = status match {
      case 1 => " (invalid command line)"
      case 2 => " (file not found)"
      case 3 => " (required tool not found)"
      case 4 => " (operation failed)"
      case _ => ""
    }
    Notice(
      Source.Link,
      "Cannot open link",
      s"xdg-open exited with status $status$detail",
    )
  }
}
