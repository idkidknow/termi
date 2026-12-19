package termi.testing

import scala.collection.immutable.ArraySeq

final class Frame private (
    val width: Int,
    val height: Int,
    val pixels: ArraySeq[Byte],
) {
  def apply(x: Int, y: Int): Int = {
    val offset = (x + y * width) * 3
    (pixels(offset) & 255) << 16 | (pixels(offset + 1) & 255) << 8 | (pixels(
      offset + 2
    ) & 255)
  }

  def crop(left: Int, top: Int, w: Int, h: Int): ArraySeq[Byte] = {
    require(left >= 0 && top >= 0 && left + w <= width && top + h <= height)
    val result = new Array[Byte](3 * w * h)
    for (row <- 0 until h)
      System.arraycopy(
        pixels.unsafeArray,
        3 * ((row + top) * width + left),
        result,
        3 * row * w,
        3 * w,
      )
    ArraySeq.unsafeWrapArray(result)
  }

  def cellSize(left: Int = 0, top: Int = 0): (Int, Int) = {
    val marker = apply(left, top)
    val w = (1 until 100).find(x => apply(left + x, top) != marker)
    val h = (1 until 100).find(y => apply(left, top + y) != marker)
    (
      w.getOrElse(sys.error("No right cell edge")),
      h.getOrElse(sys.error("No bottom cell edge")),
    )
  }
}

object Frame {
  def parse(ppm: Array[Byte]): Frame = {
    var offset = 0
    def line(): String = {
      val end = ppm.indexOf('\n'.toByte, offset)
      require(end >= offset, "Incomplete PPM header")
      val value = new String(ppm, offset, end - offset, "US-ASCII")
      offset = end + 1
      value
    }
    require(line() == "P6")
    val Array(width, height) = line().split(" ").map(_.toInt)
    require(line() == "255" && ppm.length - offset == width * height * 3)
    new Frame(width, height, ArraySeq.unsafeWrapArray(ppm.drop(offset)))
  }
}
