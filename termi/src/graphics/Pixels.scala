package termi.graphics

import cats.effect.{IO, Resource}
import scala.scalanative.unsafe.*
import termi.{Grid, MappedFile, Platform}
import termi.bindings.Pixman.*

private[termi] object Pixels {
  private val Argb = 0x20028888 // PIXMAN_a8r8g8b8, Wayland ARGB8888
  private val Abgr = 0x20038888 // PIXMAN_a8b8g8r8, RGBA bytes on little-endian
  private val Src = 1
  private val Over = 3

  private def color(out: Ptr[Color], rgb: Int, alpha: Float): Unit = {
    def channel(shift: Int): Short =
      (((rgb >>> shift) & 255) * 257 * alpha).toInt.toShort
    out._1 = channel(16)
    out._2 = channel(8)
    out._3 = channel(0)
    out._4 = (65535 * alpha).toInt.toShort
  }

  private def solid(rgb: Int): Image = {
    val rgba = stackalloc[Color]()
    color(rgba, rgb, 1f)
    Platform.handle(
      pixman_image_create_solid_fill(rgba),
      "cannot allocate pixman colour",
    )
  }

  def white: Resource[IO, Image] =
    Resource.make(IO(solid(0xffffff)))(image =>
      IO(pixman_image_unref(image)).void
    )

  private[graphics] def withRgba(g: Glyph, white: Image)(
      upload: Ptr[Byte] => Unit
  ): Unit = {
    val image = Platform.handle(
      pixman_image_create_bits_no_clear(Abgr, g.width, g.height, null, 0),
      "cannot allocate glyph image",
    )
    try {
      composite(Src, g, white, image, 0, 0, 0, 0, g.width, g.height)
      upload(pixman_image_get_data(image))
    } finally pixman_image_unref(image)
  }

  private def composite(
      op: Int,
      g: Glyph,
      tint: Image,
      dest: Image,
      x: Int,
      y: Int,
      sourceX: Int,
      sourceY: Int,
      width: Int,
      height: Int,
  ): Unit = {
    val source = if (g.colored) g.image else tint
    val mask = if (g.colored) null else g.image
    pixman_image_composite32(
      op,
      source,
      mask,
      dest,
      sourceX,
      sourceY,
      sourceX,
      sourceY,
      x,
      y,
      width,
      height,
    )
  }

  private class Buffer(dest: Image) extends Canvas {
    private def fill(
        x: Int,
        y: Int,
        w: Int,
        h: Int,
        rgb: Int,
        opacity: Float,
    ): Unit = {
      val tint = stackalloc[Color]()
      color(tint, rgb, opacity)
      val box = stackalloc[Box]()
      box._1 = x
      box._2 = y
      box._3 = x + w
      box._4 = y + h
      pixman_image_fill_boxes(Src, dest, tint, 1, box)
    }

    def begin(grid: Grid, background: Int, opacity: Float): Unit =
      fill(0, 0, grid.width, grid.height, background, opacity)

    def rect(x: Int, y: Int, width: Int, height: Int, rgb: Int): Unit =
      fill(x, y, width, height, rgb, 1f)

    private[graphics] def image(
        g: Glyph,
        x: Int,
        y: Int,
        rgb: Int,
        sourceX: Int,
        sourceY: Int,
        width: Int,
        height: Int,
    ): Unit = {
      val tint = if (g.colored) null else solid(rgb)
      try composite(Over, g, tint, dest, x, y, sourceX, sourceY, width, height)
      finally if (tint != null) pixman_image_unref(tint)
    }

    def finish(): Unit = ()
  }

  def startup(fd: Int, g: Grid): Resource[IO, Canvas] = for {
    data <- MappedFile.map(fd, g.width * g.height * 4, writable = true)
    image <- Platform.native("cannot create pixman surface")(
      pixman_image_create_bits(Argb, g.width, g.height, data, g.width * 4)
    )(p => pixman_image_unref(p))
  } yield new Buffer(image)
}
