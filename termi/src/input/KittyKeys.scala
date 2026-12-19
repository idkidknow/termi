package termi.input

import termi.bindings.Xkb.xkb_keysym_to_utf32
import termi.vt.Reports

private[termi] object KittyKeys {
  import Keys.*

  val Disambiguate = 1
  val Events = 2
  val Alternatives = 4
  val All = 8
  val Text = 16

  enum Event {
    case Press, Repeat, Release
  }

  // Releases use the original keysym and the current modifiers.
  final case class Key(sym: Int, unshifted: Int, base: Int) {
    def modifier: Int = sym match {
      case 0xffe1 | 0xffe2 => Shift
      case 0xffe3 | 0xffe4 => Ctrl
      case 0xffe9 | 0xffea => Alt
      case 0xffeb | 0xffec => Super
      case 0xffed | 0xffee => 16
      case 0xffe7 | 0xffe8 => 32
      case _ => 0
    }
  }

  // The third field identifies the physical key on a US layout.
  def baseKey(key: Int): Int = key match {
    case n if n >= 2 && n <= 13 => "1234567890-=".charAt(n - 2).toInt
    case n if n >= 16 && n <= 27 => "qwertyuiop[]".charAt(n - 16).toInt
    case n if n >= 30 && n <= 41 => "asdfghjkl;'`".charAt(n - 30).toInt
    case 43 => '\\'.toInt
    case n if n >= 44 && n <= 53 => "zxcvbnm,./".charAt(n - 44).toInt
    case _ => 0
  }

  private def special(sym: Int): Int = sym match {
    case 0xff1b => 27
    case 0xff0d => 13
    case 0xff09 | 0xfe20 => 9
    case 0xff08 => 127
    case 0xffe5 => 57358 // Caps Lock
    case 0xff14 => 57359
    case 0xff7f => 57360
    case 0xff61 => 57361
    case 0xff13 => 57362
    case 0xff67 => 57363
    case n if n >= 0xffca && n <= 0xffe0 => 57376 + n - 0xffca // F13-F35
    case n if n >= 0xffb0 && n <= 0xffb9 => 57399 + n - 0xffb0 // KP 0-9
    case 0xffae => 57409
    case 0xffaf => 57410
    case 0xffaa => 57411
    case 0xffad => 57412
    case 0xffab => 57413
    case 0xff8d => 57414
    case 0xffbd => 57415
    case 0xffac => 57416
    case 0xff96 => 57417
    case 0xff98 => 57418
    case 0xff97 => 57419
    case 0xff99 => 57420
    case 0xff9a => 57421
    case 0xff9b => 57422
    case 0xff95 => 57423
    case 0xff9c => 57424
    case 0xff9e => 57425
    case 0xff9f => 57426
    case 0x1008ff14 => 57428 // XF86AudioPlay
    case 0x1008ff31 => 57429
    case 0x1008ff15 => 57432
    case 0x1008ff97 => 57433
    case 0x1008ff3e => 57434
    case 0x1008ff17 => 57435
    case 0x1008ff16 => 57436
    case 0x1008ff1c => 57437
    case 0x1008ff11 => 57438
    case 0x1008ff13 => 57439
    case 0x1008ff12 => 57440
    case 0xffe1 => 57441 // Left modifiers
    case 0xffe3 => 57442
    case 0xffe9 => 57443
    case 0xffeb => 57444
    case 0xffed => 57445
    case 0xffe7 => 57446
    case 0xffe2 => 57447 // Right modifiers
    case 0xffe4 => 57448
    case 0xffea => 57449
    case 0xffec => 57450
    case 0xffee => 57451
    case 0xffe8 => 57452
    case 0xfe03 => 57453
    case 0xfe11 => 57454
    case _ => 0
  }

  private def printable(cp: Int): Boolean = cp >= 32 && (cp < 127 || cp >= 160)

  def commit(text: String, flags: Int): String = {
    if (text.isEmpty || (flags & (All | Text)) != (All | Text)) return text
    val points = text.codePoints().toArray.filter(printable)
    if (points.isEmpty) "" else points.mkString("\u001b[0;;", ":", "u")
  }

  def encode(
      reports: Reports,
      flags: Int,
      key: Key,
      mods: Int,
      event: Event,
  ): String = {
    val all = (flags & All) != 0
    val events = (flags & Events) != 0
    val release = event == Event.Release
    val sym = key.sym
    val active = mods & 63
    val enhanced = all || (flags & Disambiguate) != 0
    if (release && !events) return ""
    def legacy = if (release) "" else Keys.encode(reports, sym, active & 7)
    if (!enhanced && !events) return legacy

    val cp = xkb_keysym_to_utf32(sym)
    val text = printable(cp) && (active & ~Shift) == 0
    val code = special(sym)
    if (!all && (code == 9 || code == 13 || code == 127)) {
      if (release) return ""
      if (!enhanced || active == 0) return legacy
    }
    if (!all && (code >= 57441 || code >= 57358 && code <= 57360)) return ""
    if (!release && !all && text && (code == 0 || !enhanced)) return legacy
    if (!enhanced && (code != 0 || cp != 0)) return legacy

    val kind =
      if (events && event != Event.Press) ":" + (event.ordinal + 1) else ""
    val modifier =
      if (mods != 0 || kind.nonEmpty) ";" + (mods + 1) + kind else ""
    val csi = "\u001b["
    def letter(end: Char): String =
      if (modifier.isEmpty) csi + end else csi + "1" + modifier + end
    def numbered(n: Int): String = csi + n + modifier + "~"

    sym match {
      case 0xff52 => letter('A')
      case 0xff54 => letter('B')
      case 0xff53 => letter('C')
      case 0xff51 => letter('D')
      case 0xff9d => letter('E')
      case 0xff50 => letter('H')
      case 0xff57 => letter('F')
      case 0xff63 => numbered(2)
      case 0xffff => numbered(3)
      case 0xff55 => numbered(5)
      case 0xff56 => numbered(6)
      case 0xffbe => letter('P')
      case 0xffbf => letter('Q')
      case 0xffc0 => numbered(13) // CSI R is a cursor position report.
      case 0xffc1 => letter('S')
      case n if n >= 0xffc2 && n <= 0xffc9 =>
        numbered(functionNumbers(n - 0xffc2))
      case _ =>
        val primary = if (code != 0) code else key.unshifted
        if (primary == 0) return ""
        val alt = code == 0 && (flags & Alternatives) != 0
        val shifted =
          alt && (mods & Shift) != 0 && printable(cp) && cp != primary
        val base = alt && key.base != 0 && key.base != primary
        val other =
          if (base) (if (shifted) ":" + cp else ":") + ":" + key.base
          else if (shifted) ":" + cp
          else ""
        val associated =
          if (all && text && !release && (flags & Text) != 0)
            (if (modifier.isEmpty) ";;" else ";") + cp
          else ""
        csi + primary + other + modifier + associated + "u"
    }
  }
}
