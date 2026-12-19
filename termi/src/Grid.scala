package termi

final case class Grid(
    width: Int,
    height: Int,
    cw: Int,
    ch: Int,
    padX: Int,
    padY: Int,
    scale: Int,
) {
  val cols = ((width - 2 * padX) / cw).max(2).min(1024)
  val rows = ((height - 2 * padY) / ch).max(1).min(512)
  val textWidth = cols * cw
  val textHeight = rows * ch
  def column(x: Double): Double = (x * scale / 120 - padX) / cw
  def row(y: Double): Int =
    ((y * scale / 120 - padY) / ch).toInt.max(0).min(rows - 1)
  def index(x: Double, y: Double): Int =
    row(y) * cols + column(x).toInt.max(0).min(cols - 1)

  // SGR-Pixels has the same origin and physical extent as CSI 14 t.
  def pixelX(x: Double): Int =
    (x * scale / 120 - padX).toInt.max(0).min(textWidth - 1)
  def pixelY(y: Double): Int =
    (y * scale / 120 - padY).toInt.max(0).min(textHeight - 1)

  def contains(x: Double, y: Double): Boolean = {
    val px = x * scale / 120 - padX
    val py = y * scale / 120 - padY
    px >= 0 && px < textWidth && py >= 0 && py < textHeight
  }

  // Include padding and the outer half of the first and last text row.
  def scrollDirection(y: Double): Int = {
    val py = y * scale / 120
    if (py <= (padY + ch * 0.5).min(height / 3.0)) 1
    else if (py >= (padY + textHeight - ch * 0.5).max(height * 2.0 / 3)) -1
    else 0
  }
}
