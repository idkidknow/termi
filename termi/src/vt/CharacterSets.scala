package termi.vt

/** Apply DEC designations only to ASCII after UTF-8 decoding. */
private[vt] final case class CharacterSets(
    slots: Vector[Alphabet] = Vector.fill(4)(Alphabet.Ascii),
    active: Int = 0,
) {
  def designate(slot: Int, code: Int): CharacterSets = {
    val next = code match {
      case 'B' | '1' => Alphabet.Ascii
      case 'A' => Alphabet.British
      case '0' | '2' => Alphabet.Drawing
      case _ => return this
    }
    copy(slots = slots.updated(slot, next))
  }

  def translate(code: Int, shift: Int): Int =
    slots(if (shift < 0) active else shift) match {
      case Alphabet.British if code == '#' => '£'
      case Alphabet.Drawing if code >= 0x5f && code <= 0x7e =>
        Alphabet.graphics.charAt(code - 0x5f).toInt
      case _ => code
    }
}

private[vt] enum Alphabet {
  case Ascii, British, Drawing
}

private[vt] object Alphabet {
  // VT100 Special Graphics, columns 0x5f through 0x7e.
  val graphics = " ◆▒␉␌␍␊°±␤␋┘┐┌└┼⎺⎻─⎼⎽├┤┴┬│≤≥π≠£·"
}
