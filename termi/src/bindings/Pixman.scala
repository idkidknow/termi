package termi.bindings

import scala.scalanative.unsafe.*

@extern
@link("pixman-1")
private[termi] object Pixman {
  type Image = Ptr[Byte]
  type Color = CStruct4[Short, Short, Short, Short]
  type Box = CStruct4[Int, Int, Int, Int]

  def pixman_image_create_bits(
      format: Int,
      width: Int,
      height: Int,
      bits: Ptr[Byte],
      stride: Int,
  ): Image = extern
  def pixman_image_create_bits_no_clear(
      format: Int,
      width: Int,
      height: Int,
      bits: Ptr[Byte],
      stride: Int,
  ): Image = extern
  def pixman_image_create_solid_fill(color: Ptr[Color]): Image = extern
  def pixman_image_get_data(image: Image): Ptr[Byte] = extern
  def pixman_image_unref(image: Image): Int = extern
  def pixman_image_fill_boxes(
      op: Int,
      dest: Image,
      color: Ptr[Color],
      count: Int,
      rects: Ptr[Box],
  ): Int = extern
  def pixman_image_composite32(
      op: Int,
      source: Image,
      mask: Image,
      dest: Image,
      sx: Int,
      sy: Int,
      mx: Int,
      my: Int,
      dx: Int,
      dy: Int,
      width: Int,
      height: Int,
  ): Unit = extern
}
