package termi.input

import termi.Terminal
import termi.bindings.Xkb.xkb_keysym_to_utf32
import termi.vt.Reports

object Keys {
  val Shift = 1
  val Alt = 2
  val Ctrl = 4
  val Super = 8

  private[termi] val functionNumbers = Vector(15, 17, 18, 19, 20, 21, 23, 24)
  private val esc = "\u001b"
  private val csi = esc + "["

  def send(term: Terminal, symbol: Int, mods: Int): Unit =
    term.text(encode(term.screen.reports, symbol, mods))

  private[termi] def encode(reports: Reports, sym: Int, mods: Int): String = {
    def numbered(n: Int): String =
      if (mods == 0) s"$csi$n~" else s"$csi$n;${mods + 1}~"

    def literal(key: Char): String =
      if ((mods & (Shift | Ctrl)) != 0) s"$csi${key.toInt};${mods + 1}u"
      else if ((mods & Alt) != 0) esc + key
      else key.toString

    sym match {
      case 0xff8d if reports.applicationKeypad => "\u001bOM"
      case k if reports.applicationKeypad && k >= 0xffaa && k <= 0xffb9 =>
        "\u001bO" + ('j' + k - 0xffaa).toChar
      case 0xffbd if reports.applicationKeypad => "\u001bOX"
      case 0xff0d | 0xff8d => if (reports.newline) "\r\n" else literal('\r')
      case 0xff09 | 0xfe20 =>
        if ((mods & Shift) == 0) literal('\t')
        else if (mods == Shift) csi + "Z"
        else s"${csi}1;${mods + 1}Z"
      case 0xff08 => literal('\u007f')
      case 0xff1b => literal('\u001b')
      case 0xff52 | 0xff97 => reports.cursor('A', mods)
      case 0xff54 | 0xff99 => reports.cursor('B', mods)
      case 0xff51 | 0xff96 => reports.cursor('D', mods)
      case 0xff53 | 0xff98 => reports.cursor('C', mods)
      case 0xff50 | 0xff95 => reports.cursor('H', mods)
      case 0xff57 | 0xff9c => reports.cursor('F', mods)
      case 0xff63 | 0xff9e => numbered(2)
      case 0xffff | 0xff9f => numbered(3)
      case 0xff55 | 0xff9a => numbered(5)
      case 0xff56 | 0xff9b => numbered(6)
      case f if f >= 0xffbe && f < 0xffc2 =>
        val key = ('P' + f - 0xffbe).toChar
        if (mods == 0) "\u001bO" + key else s"${csi}1;${mods + 1}$key"
      case f if f >= 0xffc2 && f <= 0xffc9 =>
        numbered(functionNumbers(f - 0xffc2))
      case _ => character(xkb_keysym_to_utf32(sym), mods & ~Shift)
    }
  }

  private def character(cp: Int, mods: Int): String = {
    if (cp == 0) return ""
    val ctrl = (mods & Ctrl) != 0
    val prefix = if ((mods & Alt) != 0) esc else ""
    if (!ctrl) prefix + new String(Character.toChars(cp))
    else if (cp == ' ' || cp == '@') prefix + '\u0000'
    else if ((cp >= 'a' && cp <= 'z') || (cp >= 'A' && cp <= '_'))
      prefix + (cp & 31).toChar
    else if (cp == '?') prefix + '\u007f'
    else s"$csi$cp;${mods + 1}u"
  }
}
