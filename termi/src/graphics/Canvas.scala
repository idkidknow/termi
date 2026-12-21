package termi.graphics

import termi.{Grid, Notice, Terminal}
import termi.vt.{
  Cell,
  Color,
  CursorShape,
  FontStyle,
  Grapheme,
  Hover,
  Line,
  Underline,
  View,
}

/** After finish(), the loop may mutate the grid or release fonts even during a
 *  swap.
 */
private[termi] trait Canvas {
  def begin(grid: Grid, background: Int, opacity: Float): Unit
  def rect(x: Int, y: Int, width: Int, height: Int, color: Int): Unit
  def background(x: Int, y: Int, width: Int, height: Int, color: Int): Unit =
    rect(x, y, width, height, color)
  private[graphics] def image(
      glyph: Glyph,
      x: Int,
      y: Int,
      color: Int,
      sourceX: Int,
      sourceY: Int,
      width: Int,
      height: Int,
  ): Unit
  def finish(): Unit

  final def glyph(
      g: Glyph,
      x: Int,
      rowTop: Int,
      color: Int,
      baseline: Int,
      clipLeft: Int = Int.MinValue,
      clipRight: Int = Int.MaxValue,
  ): Unit = {
    val left = x + g.left
    val start = left.max(clipLeft)
    val width = (left + g.width).min(clipRight) - start
    if (g.image != null && width > 0 && g.height > 0)
      image(
        g,
        start,
        rowTop + baseline - g.top,
        color,
        start - left,
        0,
        width,
        g.height,
      )
  }
}

private[termi] final class Painter(
    term: Terminal,
    fonts: Fonts,
    canvas: Canvas,
    view: View,
    moving: Option[CursorRect],
) {
  private val colors = view.colors
  private val grid = term.grid
  private val thick = (grid.ch / 16).max(1)
  private val activeShape =
    if (view.cursorVisible) view.shape else CursorShape.Hidden
  // Keep a stable run boundary while the cursor blinks.
  private val caretIndex =
    if (activeShape == CursorShape.Hidden) -1 else view.y * grid.cols + view.x
  private val shape =
    if (term.cursorOn && moving.isEmpty) activeShape else CursorShape.Hidden
  private val cells = moving match {
    case Some(rect) if activeShape == CursorShape.Block =>
      new BlockCanvas(canvas, rect, colors)
    case _ => canvas
  }
  private val origin = view.top * grid.cols

  def draw(): Unit = {
    cells.begin(grid, colors.background, term.options.window.opacity.toFloat)
    var row = 0
    while (row < grid.rows) {
      val line = view.visible(row)
      var col = 0
      while (col < grid.cols) col += paint(line, row, col)
      row += 1
    }
    moving.foreach(r => cursor(r.x, r.y, r.width, activeShape))
    term.hover.filter(_.preview).foreach(preview)
    if (term.preedit.nonEmpty) preedit()
    term.notice.foreach(notice)
    if (term.flashUntil != 0)
      canvas.rect(0, 0, grid.width, 2 * thick, colors.bell)
    cells.finish()
  }

  private def isSelected(index: Int, span: Int): Boolean =
    term.tip >= origin + index && term.anchor < origin + index + span

  private def printable(cell: Cell): Boolean =
    cell.code > ' ' && cell.code <= '~' && cell.width == 1 && cell.combining.isEmpty

  private def runLength(
      line: Line,
      col: Int,
      index: Int,
      selected: Boolean,
      hover: Boolean,
  ): Int = {
    val first = line(col)
    def joins(offset: Int): Boolean = {
      val next = line(col + offset)
      val at = index + offset
      at != caretIndex && printable(next) && next.style == first.style &&
      next.link == first.link && isSelected(at, 1) == selected &&
      term.hover.exists(_.covers(at, next)) == hover
    }
    var length = 1
    while (col + length < grid.cols && joins(length)) length += 1
    length
  }

  /** Return the number of grid columns covered, independent of glyph count. */
  private def paint(line: Line, row: Int, col: Int): Int = {
    val cell = line(col)
    val index = row * grid.cols + col
    val caret = caretIndex >= index && caretIndex < index + cell.width
    val selected = isSelected(index, cell.width)
    if (
      cell.trailing || ((cell eq Cell.empty) && !caret && !selected && !view.reverseVideo)
    )
      return 1
    val x = grid.padX + col * grid.cw
    val y = grid.padY + row * grid.ch
    val pen = cell.style
    val hover = !cell.blank && term.hover.exists(_.covers(index, cell))
    val span =
      if (
        fonts.ligatures && !caret && !pen.conceal && printable(
          cell
        )
      )
        runLength(line, col, index, selected, hover)
      else cell.width
    val width = grid.cw * span
    val reverse = pen.reverse != view.reverseVideo
    val block = caret && shape == CursorShape.Block
    val fg = pen.fg.resolve(colors.foreground, colors.palette)
    val bg = pen.bg.resolve(colors.background, colors.palette)
    val ink =
      if (block) colors.cursorText
      else if (selected) colors.selectionText
      else if (reverse) bg
      else if (pen.faint) ((fg & 0xfefefe) >>> 1) + ((bg & 0xfefefe) >>> 1)
      else fg
    if (block || selected || reverse || pen.bg != Color.Default) {
      val fill =
        if (block) colors.cursor
        else if (selected) colors.selection
        else if (reverse) fg
        else bg
      cells.background(x, y, width, grid.ch, fill)
    }
    if (!pen.conceal) {
      if (span > cell.width) {
        val text = new String(
          Array.tabulate(span)(i => line(col + i).code.toChar)
        )
        fonts.drawRun(cells, pen.fontStyle, text, x, y, ink)
      } else if (!cell.blank && (cell.code != ' ' || cell.combining.nonEmpty))
        fonts.draw(
          cells,
          pen.fontStyle,
          cell.code,
          cell.combining,
          x + cell.width * fonts.letterSpacing / 2,
          y,
          ink,
          cell.width,
        )
      if (pen.underline != Underline.Off)
        underline(
          x,
          y,
          width,
          pen.underline,
          pen.underlineColor.resolve(ink, colors.palette),
          if (pen.underlineColor == Color.Default) cells else canvas,
        )
      else if (hover) underline(x, y, width, Underline.Single, ink, cells)
      if (pen.strike) cells.rect(x, y + grid.ch / 2, width, thick, ink)
    }
    if (caret) cursor(x, y, width, shape)
    span
  }

  // Keep the pattern phase continuous across cursor and ligature boundaries.
  private def underline(
      x: Int,
      y: Int,
      width: Int,
      style: Underline,
      color: Int,
      target: Canvas,
  ): Unit = {
    val bottom = y + grid.ch
    def stroke(offset: Int, left: Int = x, length: Int = width): Unit =
      target.rect(left, (bottom - offset * thick).max(y), length, thick, color)

    style match {
      case Underline.Off => ()
      case Underline.Single => stroke(2)
      case Underline.Double =>
        stroke(1)
        stroke(3)
      case _ =>
        val period = if (style == Underline.Dotted) 2 else 6
        var left = x
        while (left < x + width) {
          val unit = (left - grid.padX) / thick
          val phase = unit % period
          val end = (grid.padX + (unit + 1) * thick).min(x + width)
          style match {
            case Underline.Curly =>
              val offset = phase match {
                case 0 | 1 => 3
                case 3 | 4 => 1
                case _ => 2
              }
              stroke(offset, left, end - left)
            case Underline.Dotted if phase == 0 => stroke(2, left, end - left)
            case Underline.Dashed if phase < 4 => stroke(2, left, end - left)
            case _ => ()
          }
          left = end
        }
    }
  }

  private def cursor(x: Int, y: Int, width: Int, style: CursorShape): Unit = {
    def underline() =
      canvas.rect(x, y + grid.ch - thick, width, thick, colors.cursor)
    style match {
      case CursorShape.Underline => underline()
      case CursorShape.Beam =>
        canvas.rect(x, y, thick + 1, grid.ch, colors.cursor)
      case CursorShape.Hollow =>
        underline()
        canvas.rect(x, y, width, thick, colors.cursor)
        canvas.rect(x, y, thick, grid.ch, colors.cursor)
        canvas.rect(x + width - thick, y, thick, grid.ch, colors.cursor)
      case _ => ()
    }
  }

  private def overlayCell(cell: Cell, x: Int, y: Int, ink: Int): Unit =
    fonts.draw(
      canvas,
      FontStyle.Regular,
      cell.code,
      cell.combining,
      x + cell.width * fonts.letterSpacing / 2,
      y,
      ink,
      cell.width,
    )

  private def notice(banner: Notice.Banner): Unit = {
    val y = grid.padY + banner.row(grid.rows, view.y) * grid.ch
    val bg = colors.bell
    val ink = if (Color.isDark(bg)) 0xffffff else 0x000000
    canvas.rect(grid.padX, y, grid.textWidth, banner.lines.size * grid.ch, bg)
    def draw(line: Vector[Cell], col: Int, top: Int): Unit = {
      var x = grid.padX + col * grid.cw
      line.foreach { cell =>
        overlayCell(cell, x, top, ink)
        x += cell.width * grid.cw
      }
    }
    banner.lines.indices.foreach(row =>
      draw(banner.lines(row), banner.margin, y + row * grid.ch)
    )
    draw(banner.close, grid.cols - banner.margin - banner.close.size, y)
  }

  private def preview(link: Hover): Unit = {
    if (grid.rows < 2) return
    val uri = link.uri.value
    val row = if (link.row < grid.rows / 2) grid.rows - 1 else 0
    val y = grid.padY + row * grid.ch
    var x = grid.padX
    val limit = x + grid.textWidth
    canvas.rect(x, y, grid.textWidth, grid.ch, colors.selection)
    val cells = Grapheme.cells(uri)
    while (cells.hasNext && x < limit) {
      val cell = cells.next()
      val width = cell.width * grid.cw
      val truncate = x + width > limit || (cells.hasNext && x + width == limit)
      overlayCell(
        if (truncate) Cell(0x2026) else cell,
        x,
        y,
        colors.selectionText,
      )
      if (truncate) return
      x += width
    }
  }

  private def preedit(): Unit = {
    val cells = Grapheme.cells(term.preedit)
    var x = grid.padX + view.x * grid.cw
    val y = grid.padY + view.y * grid.ch
    while (cells.hasNext) {
      val cell = cells.next()
      val width = cell.width * grid.cw
      if (x + width > grid.padX + grid.textWidth) return
      canvas.rect(x, y, width, grid.ch, colors.preedit)
      overlayCell(cell, x, y, colors.foreground)
      canvas.rect(x, y + grid.ch - thick, width, thick, colors.preeditUnderline)
      x += width
    }
  }
}
