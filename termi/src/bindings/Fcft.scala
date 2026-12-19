package termi.bindings

import scala.scalanative.unsafe.*

/** Only the metrics prefix of fcft_font is mapped. The face owns character and
 *  grapheme images.
 */
@extern
@link("fontconfig")
@link("fcft")
private[termi] object Fcft {
  type Face = Ptr[CStruct6[CString, Int, Int, Int, Int, Int]]
  type Raster = Ptr[CStruct11[
    Int,
    Int,
    CString,
    Pixman.Image,
    Int,
    Int,
    Int,
    Int,
    Int,
    Int,
    Boolean,
  ]]
  type Cluster = Ptr[CStruct3[Int, CSize, Ptr[Raster]]]
  type TextRun = Ptr[CStruct3[Ptr[Raster], Ptr[Int], CSize]]

  @blocking def FcInit(): Int = extern
  @blocking def fcft_init(colorize: Int, syslog: Boolean, level: Int): Boolean =
    extern
  def fcft_fini(): Unit = extern
  def fcft_capabilities(): Int = extern
  @blocking def fcft_from_name(
      count: CSize,
      names: Ptr[CString],
      attributes: CString,
  ): Face = extern
  def fcft_destroy(font: Face): Unit = extern
  def fcft_rasterize_char_utf32(font: Face, cp: Int, subpixel: Int): Raster =
    extern
  def fcft_rasterize_grapheme_utf32(
      font: Face,
      n: CSize,
      text: Ptr[Int],
      subpixel: Int,
  ): Cluster = extern
  def fcft_rasterize_text_run_utf32(
      font: Face,
      n: CSize,
      text: Ptr[Int],
      subpixel: Int,
  ): TextRun = extern
  def fcft_text_run_destroy(run: TextRun): Unit = extern
}
