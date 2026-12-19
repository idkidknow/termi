package termi.bindings

import scala.scalanative.unsafe.*

@extern
@link("utf8proc")
private[termi] object Utf8proc {
  def utf8proc_charwidth(codepoint: Int): Int = extern
  def utf8proc_grapheme_break_stateful(
      left: Int,
      right: Int,
      state: Ptr[Int],
  ): Boolean = extern
}
