package termi.bench

import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.{Clock, Platform}
import termi.bindings.Fcft.*
import FreeType.*

object Fonts {
  private def now: Long = Clock.now() / 1000L

  def main(args: Array[String]): Unit = {
    Platform.initialize()
    Zone {
      val start = now
      args.toList match {
        case "fcft" :: _ => fcft(start)
        case "fontconfig" :: _ => matched(start)
        case "direct" :: file :: Nil => measure(start, toCString(file), 0)
        case _ =>
          sys.error("expected fcft, fontconfig or direct and a font file")
      }
    }
  }

  private def fcft(start: Long): Unit = {
    require(fcft_init(0, false, 1))
    try {
      val names = stackalloc[CString]()
      !names = c"monospace"
      val font = Platform.handle(
        fcft_from_name(1.toUSize, names, c"pixelsize=16"),
        "fcft_from_name",
      )
      try {
        val opened = now
        (32 until 127).foreach(cp =>
          require(fcft_rasterize_char_utf32(font, cp, 1) != null)
        )
        val ascii = now
        val cjk = fcft_rasterize_char_utf32(font, '中', 1)
        val end = now
        val extra = if (cjk == null) "" else s" ${end - ascii}"
        println(s"${opened - start} ${ascii - opened}$extra")
      } finally fcft_destroy(font)
    } finally fcft_fini()
  }

  private def matched(start: Long): Unit = {
    require(FcInit() != 0)
    val pattern =
      Platform.handle(FcNameParse(c"monospace:pixelsize=16"), "FcNameParse")
    try {
      require(FcConfigSubstitute(null, pattern, 0) != 0)
      FcDefaultSubstitute(pattern)
      val result = stackalloc[Int]()
      val matched =
        Platform.handle(FcFontMatch(null, pattern, result), "FcFontMatch")
      try {
        val path = stackalloc[CString]()
        val index = stackalloc[Int]()
        require(FcPatternGetString(matched, c"file", 0, path) == 0)
        if (FcPatternGetInteger(matched, c"index", 0, index) != 0) !index = 0
        measure(start, !path, !index)
      } finally FcPatternDestroy(matched)
    } finally FcPatternDestroy(pattern)
  }

  private def measure(start: Long, file: CString, index: Int): Unit = {
    val library = stackalloc[Ptr[Byte]]()
    val face = stackalloc[Ptr[Byte]]()
    require(FT_Init_FreeType(library) == 0)
    try {
      require(FT_New_Face(!library, file, index.toSize, face) == 0)
      try {
        require(FT_Set_Pixel_Sizes(!face, 0, 16) == 0)
        val opened = now
        val render = 4
        (32 until 127).foreach(cp =>
          require(FT_Load_Char(!face, cp.toUSize, render) == 0)
        )
        val ascii = now
        println(s"${opened - start} ${ascii - opened}")
      } finally FT_Done_Face(!face)
    } finally FT_Done_FreeType(!library)
  }
}

@extern
@link("freetype")
private object FreeType {
  type Handle = Ptr[Byte]
  def FT_Init_FreeType(library: Ptr[Handle]): Int = extern
  def FT_New_Face(
      library: Handle,
      file: CString,
      index: CLong,
      result: Ptr[Handle],
  ): Int = extern
  def FT_Set_Pixel_Sizes(face: Handle, width: Int, height: Int): Int = extern
  def FT_Load_Char(face: Handle, cp: CUnsignedLong, flags: Int): Int = extern
  def FT_Done_Face(face: Handle): Int = extern
  def FT_Done_FreeType(library: Handle): Int = extern

  def FcNameParse(name: CString): Handle = extern
  def FcConfigSubstitute(config: Handle, pattern: Handle, kind: Int): Int =
    extern
  def FcDefaultSubstitute(pattern: Handle): Unit = extern
  def FcFontMatch(config: Handle, pattern: Handle, result: Ptr[Int]): Handle =
    extern
  def FcPatternGetString(
      pattern: Handle,
      key: CString,
      index: Int,
      out: Ptr[CString],
  ): Int = extern
  def FcPatternGetInteger(
      pattern: Handle,
      key: CString,
      index: Int,
      out: Ptr[Int],
  ): Int = extern
  def FcPatternDestroy(pattern: Handle): Unit = extern
}
