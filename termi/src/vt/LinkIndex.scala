package termi.vt

/** Links from one snapshot, sorted by visible cell index. */
final class LinkIndex private[vt] (
    private[vt] val links: Vector[Hover.Plain]
) {
  private[vt] def at(index: Int, row: Int): Option[Hover] = {
    var lo = 0
    var hi = links.length
    while (lo < hi) {
      val mid = (lo + hi) >>> 1
      val link = links(mid)
      if (index < link.start) hi = mid
      else if (index >= link.end) lo = mid + 1
      else return Some(link.copy(row = row))
    }
    None
  }
}

object LinkIndex {
  val empty = new LinkIndex(Vector.empty)
}

/** The event loop copies cell references only. Text and coordinates are built
 *  off the event loop, without retaining a Page or mutable Line.
 */
final class LinkSnapshot private (
    first: Int,
    endRow: Int,
    cols: Int,
    height: Int,
    rows: IArray[IArray[Cell]],
) {
  val range: Range = first.max(0) * cols until endRow.min(height) * cols

  def scan(prefixes: List[String]): LinkIndex = {
    if (rows.isEmpty || prefixes.isEmpty) return LinkIndex.empty
    val text = new java.lang.StringBuilder
    val offsets = rows.map { line =>
      val ends = new Array[Int](line.length)
      var col = 0
      while (col < line.length) {
        val cell = line(col)
        if (!cell.trailing) {
          if (cell.blank || cell.style.conceal || cell.link.isDefined)
            text.append(' ')
          else cell.appendTo(text)
        }
        ends(col) = text.length
        col += 1
      }
      ends
    }
    val spans = LinkScanner.scan(text.toString, prefixes)
    if (spans.isEmpty) return LinkIndex.empty

    // Project whole glyphs. A history row can be wider than the current grid.
    val result = Vector.newBuilder[Hover.Plain]
    var row = 0
    var offset = 0
    var start = -1
    var end = -1
    var clipped = false
    var next = 0
    while (row < rows.length && next < spans.length) {
      val y = first + row
      val line = rows(row)
      var col = 0
      while (col < line.length && next < spans.length) {
        val span = spans(next)
        val after = offsets(row)(col)
        val right = col + line(col).width.max(1)
        if (offset >= span.start && after <= span.end) {
          if (y < 0 || y >= height || right > cols) clipped = true
          if (y >= 0 && y < height && col < cols) {
            if (start < 0) start = y * cols + col
            end = y * cols + right.min(cols)
          }
        }
        if (after >= span.end) {
          if (start >= 0 && after == span.end)
            result += Hover.Plain(span.uri, y, start, end, clipped)
          start = -1
          clipped = false
          next += 1
        }
        offset = after
        col = right
      }
      row += 1
    }
    new LinkIndex(result.result())
  }
}

object LinkSnapshot {
  private[vt] val maxCells = 4 * LinkUri.maxBytes

  def capture(page: Page, index: Int): LinkSnapshot = {
    var first = page.top + index / page.cols
    var last = first
    var size = page.line(first).logicalEnd
    while (
      size <= maxCells && first > page.first && page.line(first).continued
    ) {
      first -= 1
      size += page.line(first).logicalEnd
    }
    while (
      size <= maxCells && last + 1 < page.end && page.line(last + 1).continued
    ) {
      last += 1
      size += page.line(last).logicalEnd
    }
    // Never invent a URI boundary by splitting an overlong logical line.
    val count = if (size > maxCells) 0 else (last - first + 1).toInt
    new LinkSnapshot(
      (first - page.top).toInt,
      (last - page.top).toInt + 1,
      page.cols,
      page.rows,
      IArray.tabulate(count)(i => page.line(first + i).linkCells),
    )
  }
}
