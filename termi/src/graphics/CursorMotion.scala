package termi.graphics

import termi.Grid
import termi.vt.{CursorShape, View}

private[termi] final case class CursorRect(
    x: Int,
    y: Int,
    width: Int,
    height: Int,
) {
  def draw(canvas: Canvas, color: Int): Unit =
    canvas.rect(x, y, width, height, color)
}

/** Track the cell origin independently of cursor style and visibility. */
private[termi] final class CursorMotion {
  private case class Position(x: Double, y: Double, columns: Int) {
    def samePoint(other: Position): Boolean = x == other.x && y == other.y

    def rect(grid: Grid): CursorRect = {
      val right = grid.padX + grid.textWidth
      val bottom = grid.padY + grid.textHeight
      val left = x.round.toInt.max(grid.padX).min(right - grid.cw)
      val top = y.round.toInt.max(grid.padY).min(bottom - grid.ch)
      CursorRect(left, top, (columns * grid.cw).min(right - left), grid.ch)
    }
  }

  private case class Slide(
      from: Position,
      to: Position,
      start: Long,
      duration: Long,
  ) {
    def sample(now: Long): Position = {
      if (now - start >= duration) return to
      val left = 1.0 - (now - start).toDouble / duration
      Position(
        to.x + (from.x - to.x) * left * left,
        to.y + (from.y - to.y) * left * left,
        from.columns,
      )
    }
  }

  private var last = Option.empty[Position]
  private var slide = Option.empty[Slide]

  def active: Boolean = slide.nonEmpty

  def reset(): Unit = {
    last = None
    slide = None
  }

  def step(
      view: View,
      grid: Grid,
      durationMs: Int,
      now: Long,
      cursorOn: Boolean,
  ): Option[CursorRect] = {
    if (!cursorOn || !view.cursorVisible || view.shape == CursorShape.Hidden) {
      // Resume from the last visible frame, even if the cursor moved while hidden.
      slide = None
      return None
    }

    val line = view.visible(view.y)
    val col = if (line(view.x).trailing) view.x - 1 else view.x
    val target = Position(
      grid.padX + col * grid.cw,
      grid.padY + view.y * grid.ch,
      line(col).width,
    )
    val current = slide match {
      case Some(s) => s.sample(now)
      case None => last.getOrElse(target)
    }
    if (current.samePoint(target)) {
      slide = None
      last = Some(target)
      None
    } else {
      if (slide.forall(s => !s.to.samePoint(target)))
        slide = Some(Slide(current, target, now, durationMs * 1000000L))
      last = Some(current)
      Some(current.rect(grid))
    }
  }
}
