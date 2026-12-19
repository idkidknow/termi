package termi.vt

import scala.collection.mutable.ArrayDeque

/** Zero-based scrolling margins. The bottom and right edges are exclusive. */
private[vt] final case class Margins(
    left: Int,
    top: Int,
    right: Int,
    bottom: Int,
) {
  def hasColumn(x: Int): Boolean = x >= left && x < right
  def hasRow(y: Int): Boolean = y >= top && y < bottom
  def contains(x: Int, y: Int): Boolean = hasColumn(x) && hasRow(y)
  def fullWidth(cols: Int): Boolean = left == 0 && right == cols
}

/** Absolute row numbers stay stable when new output scrolls into view. */
final class Page(
    private var width: Int,
    private var height: Int,
    private var limit: Int,
) {
  private val lines = ArrayDeque.fill(height)(new Line(width))
  private var discarded = 0L
  private var offset = 0

  private[termi] val keyboard = new KeyboardMode
  private[termi] val pointer = new PointerStack
  var x = 0
  var y = 0
  var wrapPending = false

  def cols: Int = width
  def rows: Int = height
  def history: Int = lines.length - height
  def first: Long = discarded
  def live: Long = first + history
  def top: Long = live - offset
  def end: Long = first + lines.length
  def atBottom: Boolean = offset == 0
  def cursor: Int = y * cols + x
  def contains(row: Long): Boolean = row >= first && row < end
  def line(row: Long): Line = lines((row - first).toInt)
  def visible(row: Int): Line = line(top + row)
  def apply(row: Int): Line = lines(history + row)
  def current: Line = apply(y)

  private[vt] def replaceCurrent(row: Line): Unit = lines(history + y) = row

  // A late VS15 can undo one scroll, including reuse of the oldest row.
  private[vt] def beforeWrap(region: Margins): () => Unit = {
    val col = x
    val row = y
    val scrolling = row == region.bottom - 1 && region.hasColumn(col)
    val start = if (scrolling) region.top else row
    val end =
      if (scrolling) (region.bottom + 1).min(rows) else (row + 2).min(rows)
    val saved =
      Array.tabulate(end - start)(i => apply(start + i).snapshot(width))
    val oldHistory = history
    val oldFirst = first
    val oldOffset = offset
    val head =
      if (
        scrolling && history == limit && history > 0 && region.fullWidth(width)
        && start == 0 && region.bottom == height
      ) Some(lines.head.snapshot(lines.head.columns))
      else None
    () => {
      if (history > oldHistory) lines.removeLast()
      if (discarded > oldFirst) {
        head.foreach { old =>
          lines.removeLast()
          lines.prepend(old)
        }
        // With no scrollback the evicted row was still visible.
        clipOutputs(head.getOrElse(saved.head), false)
      }
      discarded = oldFirst
      offset = oldOffset
      saved.indices.foreach(i => lines(history + start + i) = saved(i))
      move(col, row)
    }
  }

  def move(col: Int, row: Int): Unit = {
    y = row.max(0).min(height - 1)
    x = col.max(0).min(width - 1)
    wrapPending = false
  }

  def scroll(amount: Int): Boolean = {
    val old = offset
    offset = (offset.toLong + amount).max(0L).min(history.toLong).toInt
    offset != old
  }

  private def clipOutputs(row: Line, clipped: Boolean): Unit =
    if (row.marks.nonEmpty)
      row.marks.foreach { m =>
        if (m.kind == ShellIntegration.Kind.Output) m.command.clipped = clipped
      }

  private def discardHead(): Line = {
    val old = lines.removeHead()
    clipOutputs(old, true)
    discarded += 1
    old
  }

  def clearHistory(): Unit = {
    while (lines.length > height) discardHead()
    offset = 0
  }

  private[vt] def historyLimit(n: Int): Unit = {
    limit = n
    while (history > limit) discardHead()
    offset = offset.min(history)
  }

  def clear(fill: Cell, selective: Boolean = false): Unit =
    (0 until height).foreach(row => apply(row).clear(fill, selective))

  private def fresh(cols: Int, fill: Cell, capacity: Int): Line = {
    if (lines.length < capacity) new Line(cols, fill)
    else {
      val old = discardHead()
      if (old.columns != cols) new Line(cols, fill)
      else {
        old.clear(fill)
        old
      }
    }
  }

  private def advance(fill: Cell): Unit = {
    lines.append(fresh(width, fill, height + limit))
    if (offset != 0) offset = (offset + 1).min(history)
  }

  // Only full-width scrolling can move rows into history.
  private[vt] def scrollRows(region: Margins, amount: Int, fill: Cell): Unit = {
    val Margins(left, start, right, until) = region
    if (!region.fullWidth(width)) {
      val dest = Range(start, until)
      val order = if (amount > 0) dest else dest.reverse
      order.foreach { row =>
        val source = row + amount
        val target = apply(row)
        if (region.hasRow(source))
          target.copyFrom(apply(source), left, right, fill)
        else {
          target.erase(left, right, fill)
          target.continued = false
        }
      }
      if (until < height) apply(until).continued = false
      return
    }
    val count = amount.abs.min(until - start)
    if (count <= 0) return
    if (amount > 0 && start == 0 && until == height && count < height) {
      var n = count
      while (n > 0) {
        advance(fill)
        n -= 1
      }
    } else {
      val base = history + start
      val size = until - start
      if (amount > 0) {
        var i = 0
        while (i < size - count) {
          lines(base + i) = lines(base + i + count)
          i += 1
        }
        while (i < size) {
          lines(base + i) = new Line(width, fill)
          i += 1
        }
      } else {
        var i = size - 1
        while (i >= count) {
          lines(base + i) = lines(base + i - count)
          i -= 1
        }
        while (i >= 0) {
          lines(base + i) = new Line(width, fill)
          i -= 1
        }
      }
      apply(start).continued = false
      if (until < height) apply(until).continued = false
    }
  }

  /** Reflow the viewport and the logical line crossing its top. Older rows keep
   *  their widths.
   */
  def resize(newCols: Int, newRows: Int): Unit = {
    if (newCols == width && newRows == height) return
    val oldCursor = live + y
    val oldTop = top
    var start = (lines.length - newRows.max(height)).max(0)
    while (start > 0 && lines(start).continued) start -= 1
    val reflow = newCols != width || (start until history).exists(i =>
      lines(i).columns != newCols
    )
    val minimumEnd = first + start + newRows
    val cursorLine =
      if (reflow) rewrap(start, oldCursor, newCols, newRows)
      else oldCursor

    while (
      end > minimumEnd && end - 1 > cursorLine &&
      lines.last.used == 0 && !lines.last.continued
    )
      lines.removeLast()
    while (end < minimumEnd) lines.append(new Line(newCols))

    width = newCols
    height = newRows
    historyLimit(limit)
    y = (cursorLine - live).max(0L).min(height - 1L).toInt
    if (offset > 0) offset = (live - oldTop).max(0L).min(history.toLong).toInt
  }

  private def rewrap(
      start: Int,
      cursorLine: Long,
      newCols: Int,
      newRows: Int,
  ): Long = {
    // One logical line can fill the entire history. Reserve room for trailing blanks.
    val capacity = limit + newRows + height
    val sourceTop = first + start
    val source = lines.drop(start)
    lines.takeInPlace(start)
    var newCursor = sourceTop
    val cursorCol = if (wrapPending) x + 1 else x
    var col = 0
    def next(continuation: Boolean): Unit = {
      val row = fresh(newCols, Cell.empty, capacity)
      row.continued = continuation
      lines.append(row)
      col = 0
    }
    def markCursor(): Unit = {
      newCursor = end - 1
      wrapPending = col == newCols
      x = col.min(newCols - 1)
    }
    source.indices.foreach { i =>
      val old = source(i)
      val caret = sourceTop + i == cursorLine
      if (i == 0 || !old.continued) next(false)
      val wraps = i + 1 < source.length && source(i + 1).continued
      val content = if (wraps) old.logicalEnd else old.used
      val until = if (caret) content.max(cursorCol) else content
      // Move boundaries with the leading cell without extending the row.
      var marks = old.marks
      if (marks.nonEmpty) marks = marks.reverse.sortBy(_.col)
      var from = 0
      while (from < until) {
        val cell = old(from)
        val span = cell.width.max(1)
        if (col + span > newCols) {
          lines.last.padding = col < newCols
          next(true)
        }
        if (caret && from <= cursorCol && from + span > cursorCol)
          markCursor()
        while (marks.nonEmpty && marks.head.col < from + span) {
          lines.last.mark(marks.head.copy(col = col))
          marks = marks.tail
        }
        if (!cell.trailing) lines.last.put(col, cell)
        col += span
        from += span
      }
      if (marks.nonEmpty)
        marks.foreach(m => lines.last.mark(m.copy(col = col)))
      if (caret && cursorCol >= until) markCursor()
    }
    newCursor
  }

  /** Return a boundary between characters. A wide glyph has one midpoint. */
  def edge(row: Long, column: Double, backward: Boolean): Long = {
    if (row < first) return first * cols
    if (row >= end) return end * cols
    val base = row * cols
    val text = line(row)
    if (column <= 0) return base
    if (column >= cols) return base + cols
    val at = column.toInt
    val start = if (at > 0 && text(at).trailing) at - 1 else at
    val span = text(start).width.min(cols - start)
    val middle = start + 0.5 * span
    val right = column > middle || (column == middle && backward)
    base + (if (right) start + span else start)
  }

  def wordAt(position: Long): (Long, Long) = {
    val base = position / cols * cols
    val text = line(position / cols)
    def group(i: Int): Int = {
      val c = if (text(i).trailing) text(i - 1) else text(i)
      if (c.blank || Character.isWhitespace(c.code)) 0
      else if (Character.isLetterOrDigit(c.code) || c.code == '_') 1
      else 2
    }
    var left = (position - base).toInt
    var right = left
    val kind = group(left)
    while (left > 0 && group(left - 1) == kind) left -= 1
    val limit = cols.min(text.columns)
    while (right + 1 < limit && group(right + 1) == kind) right += 1
    (base + left, base + right)
  }

  def selection(anchor: Long, tip: Long): String = {
    if (anchor < 0 || tip < anchor) return ""
    text(
      anchor / cols,
      (anchor % cols).toInt,
      tip / cols,
      (tip % cols).toInt + 1,
    )
  }

  private[vt] def text(
      start: Long,
      left: Int,
      stop: Long,
      right: Int,
  ): String = {
    val out = new java.lang.StringBuilder
    var row = start.max(first)
    val last = stop.min(end - 1)
    while (row <= last) {
      val text = line(row)
      var col = if (row == start) left else 0
      if (col > 0 && text(col).trailing) col -= 1
      val until =
        if (row == stop) right.min(text.columns)
        else text.columns
      var spaces = 0
      while (col < until) {
        val c = text(col)
        if (!c.trailing) {
          if (c.blank) spaces += 1
          else {
            while (spaces > 0) {
              out.append(' ')
              spaces -= 1
            }
            c.appendTo(out)
          }
        }
        col += 1
      }
      row += 1
      if (row <= last && !line(row).continued) out.append('\n')
    }
    out.toString
  }
}
