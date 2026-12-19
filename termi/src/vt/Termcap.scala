package termi.vt

// XTGETTCAP returns literal ESC bytes and unexpanded terminfo parameters.
private[vt] object Termcap {
  private def hex(ascii: String): String = {
    val digits = "0123456789ABCDEF"
    val result = new java.lang.StringBuilder(2 * ascii.length)
    ascii.foreach { c =>
      result.append(digits(c >> 4)).append(digits(c & 15))
    }
    result.toString
  }

  private val clipboard = hex("Ms")
  private val initColor =
    "\u001b]4;%p1%d;rgb:%p2%{255}%*%{1000}%/%2.2X/%p3%{255}%*%{1000}%/%2.2X/%p4%{255}%*%{1000}%/%2.2X\u001b\\"
  private val values = Map(
    "TN" -> "termi",
    "name" -> "termi",
    "Co" -> "256",
    "colors" -> "256",
    "Tc" -> "", // Boolean capabilities have no '=' or value.
    "cc" -> "",
    "ccc" -> "",
    "Ic" -> initColor,
    "initc" -> initColor,
    "oc" -> "\u001b]104\u0007",
    "Smulx" -> "\u001b[4:%p1%dm",
    "Setulc" -> "\u001b[58:2::%p1%{65536}%/%d:%p1%{256}%/%{255}%&%d:%p1%{255}%&%dm",
    "Setulc1" -> "\u001b[58:5:%p1%dm",
    "ol" -> "\u001b[59m",
    "Sync" -> "\u001b[?2026%?%p1%{1}%-%tl%eh%;",
    "Ms" -> "\u001b]52;%p1%s;%p2%s\u0007",
  ).map { (name, value) =>
    hex(name) -> (if (value.isEmpty) "" else "=" + hex(value))
  }

  def query(names: String, allowCopy: Boolean, output: Output): Unit =
    names.split(';').foreach { raw =>
      if (
        raw.nonEmpty && raw.length % 2 == 0 &&
        raw.forall(c => "0123456789ABCDEFabcdef".contains(c))
      ) {
        val name = raw.toUpperCase
        val value =
          if (name == clipboard && !allowCopy) None else values.get(name)
        value match {
          case Some(data) => output.send(s"\u001bP1+r$name$data\u001b\\")
          case None => output.send(s"\u001bP0+r$name\u001b\\")
        }
      }
    }
}
