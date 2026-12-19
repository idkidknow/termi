package termi.pty

import scala.scalanative.unsafe.*

@link("ncursesw")
@extern
private object Curses {
  def setupterm(term: CString, fd: Int, error: Ptr[CInt]): CInt = extern
  def tigetflag(name: CString): CInt = extern
  def tigetnum(name: CString): CInt = extern
  def tigetstr(name: CString): CString = extern
  // Scala Native passes Any* as unboxed C varargs at the call site.
  def tparm(capability: CString, args: Any*): CString = extern
}

private object Terminfo {
  require(Curses.setupterm(null, 1, null) == 0, "setupterm")

  private def lookup(name: String)(using Zone): CString = {
    val value = Curses.tigetstr(toCString(name))
    require(
      value != null && value.toLong != -1L,
      s"Missing terminfo capability $name",
    )
    value
  }

  def apply(name: String): String = Zone { fromCString(lookup(name)) }

  def params(name: String, first: Int, second: Int = 0): String = Zone {
    fromCString(Curses.tparm(lookup(name), first.toLong, second.toLong))
  }

  def saveCapabilities(): Unit = {
    require(Curses.tigetflag(c"Tc") == 1 && Curses.tigetflag(c"ccc") == 1)
    val colors = Curses.tigetnum(c"colors").toString
    val values = Seq(
      "TN" -> "termi",
      "name" -> "termi",
      "Co" -> colors,
      "colors" -> colors,
      "Tc" -> "",
      "ccc" -> "",
      "cc" -> "",
      "Ic" -> apply("initc"),
    ) ++
      Seq("initc", "oc", "Smulx", "Setulc", "Setulc1", "ol", "Sync", "Ms").map(
        name => name -> apply(name)
      )
    Tty.save(
      "caps",
      values
        .map { case (name, value) =>
          name + "=" + value.getBytes("UTF-8").map(b => f"$b%02X").mkString
        }
        .mkString("\n"),
    )
  }
}
