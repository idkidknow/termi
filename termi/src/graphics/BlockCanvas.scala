package termi.graphics

import termi.Grid
import termi.config.Colors

/** Recolor only the pixels under the moving block, in the original paint order.
 */
private[graphics] final class BlockCanvas(
    out: Canvas,
    block: CursorRect,
    colors: Colors,
) extends Canvas {
  def begin(grid: Grid, background: Int, opacity: Float): Unit = {
    out.begin(grid, background, opacity)
    // Empty cells and cells with the default background have no fill of their own.
    block.draw(out, colors.cursor)
  }

  def finish(): Unit = out.finish()

  override def background(
      x: Int,
      y: Int,
      width: Int,
      height: Int,
      color: Int,
  ): Unit =
    split(x, y, width, height, color, colors.cursor)(out.rect)

  def rect(x: Int, y: Int, width: Int, height: Int, color: Int): Unit =
    split(x, y, width, height, color, colors.cursorText)(out.rect)

  private[graphics] def image(
      glyph: Glyph,
      x: Int,
      y: Int,
      color: Int,
      sourceX: Int,
      sourceY: Int,
      width: Int,
      height: Int,
  ): Unit =
    if (glyph.colored)
      out.image(glyph, x, y, color, sourceX, sourceY, width, height)
    else
      split(x, y, width, height, color, colors.cursorText) {
        (left, top, w, h, ink) =>
          out.image(
            glyph,
            left,
            top,
            ink,
            sourceX + (left - x),
            sourceY + (top - y),
            w,
            h,
          )
      }

  // Disjoint pieces keep the glyph's antialiased edges from blending twice.
  private inline def split(
      x: Int,
      y: Int,
      w: Int,
      h: Int,
      outside: Int,
      inside: Int,
  )(
      inline draw: (Int, Int, Int, Int, Int) => Unit
  ): Unit = {
    val left = x.max(block.x)
    val top = y.max(block.y)
    val right = (x + w).min(block.x + block.width)
    val bottom = (y + h).min(block.y + block.height)
    if (left >= right || top >= bottom) draw(x, y, w, h, outside)
    else {
      if (top > y) draw(x, y, w, top - y, outside)
      if (bottom < y + h) draw(x, bottom, w, y + h - bottom, outside)
      if (left > x) draw(x, top, left - x, bottom - top, outside)
      if (right < x + w) draw(right, top, x + w - right, bottom - top, outside)
      draw(left, top, right - left, bottom - top, inside)
    }
  }
}
