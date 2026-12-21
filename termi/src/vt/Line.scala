package termi.vt

/** Only the leading cell of a wide glyph owns its text and link. */
final class Line(val columns: Int, blank: Cell = Cell.empty) {
  import ShellIntegration.{Kind, Mark}
  private val cells = Array.fill(columns)(blank)
  var continued = false
  var padding = false
  private[vt] var marks = List.empty[Mark]

  // Keep the newest boundary when a prompt is redrawn in place.
  private[vt] def mark(m: Mark): Unit = {
    val previous = marks.filterNot(p => p.col == m.col && p.kind == m.kind)
    marks = m :: previous.take(63)
  }

  def apply(col: Int): Cell =
    if (col < 0 || col >= columns) Cell.empty else cells(col)

  private def glyphStart(col: Int): Int =
    if (col > 0 && cells(col).trailing) col - 1 else col

  private def glyphEnd(until: Int): Int =
    if (until < columns && cells(until).trailing) until + 1 else until

  private[vt] def snapshot(width: Int): Line = {
    val line = new Line(width)
    line.continued = continued
    line.padding = padding
    line.marks = marks
    Array.copy(cells, 0, line.cells, 0, columns.min(width))
    line
  }

  def logicalEnd: Int = if (padding && columns > 1) columns - 1 else columns

  private[vt] def linkCells: IArray[Cell] = {
    val copy = new Array[Cell](logicalEnd)
    Array.copy(cells, 0, copy, 0, copy.length)
    IArray.unsafeFromArray(copy)
  }

  def used: Int = {
    var end = logicalEnd
    while (end > 0 && (cells(end - 1) eq Cell.empty)) end -= 1
    end
  }

  private def paint(from: Int, until: Int, value: Cell): Unit = {
    var i = from
    while (i < until) {
      cells(i) = value
      i += 1
    }
  }

  def clear(fill: Cell, selective: Boolean = false): Unit = {
    if (selective) erase(0, columns, fill, selective = true)
    else paint(0, columns, fill)
    if (!selective || used == 0) {
      continued = false
      marks = Nil
    }
    padding = false
  }

  def put(col: Int, cell: Cell): Unit = {
    val end = col + cell.width
    val wide = cell.width == 2
    if (
      (cells(col) ne Cell.empty) || (wide && (cells(col + 1) ne Cell.empty))
    ) {
      val left = glyphStart(col)
      val right = glyphEnd(end)
      if (marks.nonEmpty)
        marks = marks.filterNot(m =>
          m.command.phase == Kind.End && m.inside(left, right)
        )
      if (left != col) cells(left) = Cell.empty
      if (right != end) cells(end) = Cell.empty
    }
    cells(col) = cell
    if (wide) cells(col + 1) = Cell.tail
    if (end >= columns) padding = false
  }

  def erase(
      from: Int,
      until: Int,
      fill: Cell,
      selective: Boolean = false,
  ): Unit = {
    if (until <= from) return
    val left = glyphStart(from)
    val right = glyphEnd(until)
    // Preserve the active OSC 133 boundary across EL and progress-bar redraws.
    if (marks.nonEmpty)
      marks = marks.filterNot(m =>
        m.inside(left, right) && !m.anchored(left) &&
          (!selective || !cells(glyphStart(m.cell)).protectedText)
      )
    if (!selective) paint(left, right, fill)
    else {
      var col = left
      while (col < right) {
        val cell = cells(col)
        val next = col + cell.width.max(1)
        if (!cell.protectedText) paint(col, next, fill)
        col = next
      }
    }
    if (right == columns) padding = false
  }

  private def splitAt(pos: Int, fill: Cell): Unit =
    if (pos > 0 && pos < columns && cells(pos).trailing) {
      cells(pos - 1) = fill
      cells(pos) = fill
    }

  def copyFrom(source: Line, from: Int, until: Int, fill: Cell): Unit = {
    if (marks.nonEmpty || source.marks.nonEmpty) {
      def inside(m: Mark): Boolean = m.inside(from, until)
      marks = (source.marks.filter(inside) ::: marks.filterNot(inside)).take(64)
    }
    splitAt(from, fill)
    splitAt(until, fill)
    Array.copy(source.cells, from, cells, from, until - from)
    if (cells(from).trailing) cells(from) = fill
    if (cells(until - 1).width == 2) cells(until - 1) = fill
    if (until == columns) padding = false
    continued = false
  }

  /** Shift the half-open span right for insertion or left for deletion. */
  def shift(from: Int, until: Int, amount: Int, fill: Cell): Unit = {
    val n = amount.abs.min(until - from)
    if (n <= 0) return
    if (marks.nonEmpty)
      marks = marks.flatMap { m =>
        if (!m.inside(from, until) || m.anchored(from)) Some(m)
        else {
          val moved = m.copy(col = m.col + n * amount.sign)
          Option.when(moved.inside(from, until))(moved)
        }
      }
    splitAt(from, fill)
    splitAt(until, fill)
    if (amount > 0) {
      splitAt(until - n, fill)
      Array.copy(cells, from, cells, from + n, until - from - n)
      paint(from, from + n, fill)
    } else {
      splitAt(from + n, fill)
      Array.copy(cells, from + n, cells, from, until - from - n)
      paint(until - n, until, fill)
    }
    if (until == columns) padding = false
  }
}
