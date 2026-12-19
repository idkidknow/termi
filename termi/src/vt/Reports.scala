package termi.vt

final class Reports(output: Output) {
  var applicationCursor = false
  var applicationKeypad = false
  var newline = false
  var bracketedPaste = false
  var focusEvents = false
  private var tracking = 0
  def mouseMode: Int = tracking
  def mouseMode_=(value: Int): Unit = {
    if (tracking != value) {
      held = 0
      positioned = false
    }
    tracking = value
  }
  private var encoding = 0
  def mouseFormat: Int = encoding
  def mouseFormat_=(value: Int): Unit = {
    // A change of coordinate units invalidates the previous position.
    if ((encoding == 1016) != (value == 1016)) positioned = false
    encoding = value
  }

  private var positioned = false
  private var row = 0
  private var col = 0
  private var held = 0

  def reset(): Unit = {
    applicationCursor = false
    applicationKeypad = false
    newline = false
    bracketedPaste = false
    focusEvents = false
    mouseMode = 0
    mouseFormat = 0
    positioned = false
    held = 0
  }

  def text(s: String, paste: Boolean = false): Unit =
    if (s.nonEmpty) {
      if (paste && bracketedPaste)
        output.send("\u001b[200~" + s + "\u001b[201~")
      else output.send(s)
    }

  def focus(in: Boolean): Unit =
    if (focusEvents) output.send(if (in) "\u001b[I" else "\u001b[O")

  def cursor(key: Char, mods: Int = 0): String =
    if (mods != 0) s"\u001b[1;${mods + 1}$key"
    else if (applicationCursor) s"\u001bO$key"
    else s"\u001b[$key"

  def mouseMove(y: Int, x: Int, mods: Int): Unit = {
    if (positioned && row == y && col == x) return
    positioned = true
    row = y
    col = x
    if (mouseMode == 1003 || (mouseMode == 1002 && held != 0)) {
      val button = if (held == 0) 3 else Integer.numberOfTrailingZeros(held)
      report(32 + button, mods, release = false)
    }
  }

  def mouseButton(button: Int, down: Boolean, mods: Int): Unit = {
    if (mouseMode == 0) return
    if (button <= 3) {
      val mask = 1 << (button - 1)
      if (down) held |= mask else held &= ~mask
      if (down || mouseMode != 9)
        report(button - 1, if (mouseMode == 9) 0 else mods, !down)
    } else if (down) report(64 + button - 4, mods, release = false)
  }

  private def report(button: Int, mods: Int, release: Boolean): Unit = {
    val sgr = mouseFormat == 1006 || mouseFormat == 1016
    val code = (if (release && !sgr) 3 else button) | (mods << 2)
    val x = col + 1
    val y = row + 1
    mouseFormat match {
      case 1006 | 1016 =>
        val event = if (release) 'm' else 'M'
        output.send(s"\u001b[<$code;$x;$y$event")
      case 1015 => output.send(s"\u001b[${code + 32};$x;${y}M")
      case _ =>
        val max = if (mouseFormat == 1005) 2015 else 223
        if (x <= max && y <= max) {
          if (mouseFormat == 1005)
            output.send(
              "\u001b[M" + (code + 32).toChar + (x + 32).toChar + (y + 32).toChar
            )
          else
            output.send(
              Array[Byte](
                27,
                91,
                77,
                (code + 32).toByte,
                (x + 32).toByte,
                (y + 32).toByte,
              )
            )
        }
    }
  }
}

/** Kitty keyboard modes belong to each screen independently of the saved
 *  cursor.
 */
private[termi] final class KeyboardMode {
  private var saved = List.empty[Int]
  private var current = 0
  def flags: Int = current

  private[vt] def reset(): Unit = {
    current = 0
    saved = Nil
  }

  private[vt] def update(s: Sequence, output: Output): Unit = {
    val bits = s.first & 31
    s.prefix match {
      case '?' if s.args.length == 1 && s.first == 0 =>
        output.send(s"\u001b[?${current}u")
      case '>' if s.args.length == 1 =>
        saved = current :: saved.take(15)
        current = bits
      case '<' if s.args.length == 1 =>
        saved.drop(s.count - 1) match {
          case previous :: rest =>
            current = previous
            saved = rest
          case Nil => reset()
        }
      case '=' if s.args.length <= 2 =>
        s.param(1) match {
          case 1 => current = bits
          case 2 => current |= bits
          case 3 => current &= ~bits
          case _ => ()
        }
      case _ => ()
    }
  }
}
