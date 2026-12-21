package termi.vt

import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.{CodingErrorAction, StandardCharsets}

/** UTF-8 scalars and control sequences can span any number of reads. */
private[vt] final class Parser(screen: Screen) {
  private enum State {
    case Text, Escape, Intermediate, Csi, Osc, Dcs, Ignore, Terminator
  }
  import State.*

  private val decoder = StandardCharsets.UTF_8
    .newDecoder()
    .onMalformedInput(CodingErrorAction.REPLACE)
    .onUnmappableCharacter(CodingErrorAction.REPLACE)
  private val bytes = ByteBuffer.allocate(8192)
  private val chars = CharBuffer.allocate(8192)
  private val payload = new java.lang.StringBuilder
  private var focused = false
  private var allowCopy = false
  private var cleanOsc = true
  private var clipboard = Option.empty[Osc52]
  private var state = Text
  private var stringKind = Ignore
  private var intermediate = 0
  private var discard = false

  def focus(in: Boolean): Unit = {
    focused = in
    // A background OSC 52 must stay blocked even if focus returns before ST.
    if (!in) cancelCopy()
  }

  def cancelCopy(): Unit = {
    allowCopy = false
    if (clipboard.isDefined) discard = true
    clipboard = None
  }

  def feed(input: Array[Byte], count: Int): Unit = {
    require(count >= 0 && count <= input.length)
    var offset = 0
    while (offset < count) {
      // The decoder must see an ASCII byte that interrupts a split UTF-8 sequence.
      if (bytes.position() == 0)
        while (offset < count && input(offset) >= 0) {
          accept(input(offset).toInt)
          offset += 1
        }
      if (offset < count) {
        val n = bytes.remaining().min(count - offset)
        bytes.put(input, offset, n)
        offset += n
        decode(false)
      }
    }
  }

  private def decode(end: Boolean): Unit = {
    bytes.flip()
    chars.clear()
    decoder.decode(bytes, chars, end)
    bytes.compact()
    chars.flip()
    while (chars.hasRemaining()) {
      val c = chars.get()
      if (Character.isHighSurrogate(c) && chars.hasRemaining())
        accept(Character.toCodePoint(c, chars.get()))
      else accept(c.toInt)
    }
  }

  def finish(): Unit = {
    if (bytes.position() > 0) decode(true)
    decoder.reset()
    begin(Text)
  }

  private def begin(kind: State): Unit = {
    payload.setLength(0)
    clipboard = None
    discard = false
    cleanOsc = true
    state = kind
  }

  private def finish(kind: State, terminator: String = "\u001b\\"): Unit = {
    if (discard) {
      if (kind == Osc && payload.indexOf("8;") == 0) screen.endLink()
    } else
      kind match {
        case Osc if clipboard.isDefined =>
          clipboard.flatMap(_.finish()).foreach(screen.copyToClipboard)
        case Osc
            if !cleanOsc && (payload
              .indexOf("7;") == 0 || payload.indexOf("133;") == 0) =>
          ()
        case Osc => screen.osc(payload.toString, terminator)
        case Dcs => screen.dcs(payload.toString)
        case _ => ()
      }
    begin(Text)
  }

  private def append(cp: Int, limit: Int): Unit = {
    if (payload.length + Character.charCount(cp) <= limit)
      payload.appendCodePoint(cp)
    else discard = true
  }

  private def stringChar(cp: Int): Unit = {
    if (discard || state == Ignore) return
    if (Character.isISOControl(cp) || cp == 0xfffd) cleanOsc = false
    clipboard match {
      case Some(write) =>
        if (!write.append(cp)) {
          clipboard = None
          discard = true
        }
      case None if state == Osc && cp == ';' && Osc52.header(payload) =>
        if (allowCopy && Osc52.accepts(payload.substring(3)))
          clipboard = Some(new Osc52)
        else discard = true
      case None if cp >= 0x20 && cp != 0x7f =>
        append(cp, LinkUri.maxBytes + 2)
      case None if state == Osc =>
        // Stripping controls can turn a malformed OSC into a valid clipboard write or URL.
        allowCopy = false
        if (payload.indexOf("8;") == 0) discard = true
      case _ => ()
    }
  }

  private def accept(cp: Int): Unit = {
    if (state == Text && cp >= 0x20 && (cp < 0x7f || cp >= 0xa0))
      screen.print(cp)
    else if (cp == 0x18 || cp == 0x1a) { // CAN, SUB
      screen.cancelRepeat()
      begin(Text)
    } else
      state match {
        case Osc | Dcs | Ignore =>
          if (cp == 0x1b) {
            stringKind = state
            state = Terminator
          } else if (cp == 0x9c) finish(state)
          else if (state == Osc && cp == 7) finish(state, "\u0007")
          else stringChar(cp)
        case Terminator =>
          if (cp == '\\') finish(stringKind)
          else {
            begin(Escape)
            accept(cp)
          }
        case _ if cp == 0x1b =>
          if (state != Text) screen.cancelRepeat()
          state = Escape
        case _ if cp < 0x20 =>
          screen.cancelRepeat()
          screen.control(cp)
        case _ if cp == 0x7f => ()
        case _ if cp >= 0x80 && cp <= 0x9f => escape(cp - 0x40)
        case Text => screen.print(cp)
        case Escape => escape(cp)
        case Intermediate =>
          state = Text
          screen.escape(intermediate, cp)
        case Csi =>
          if (cp >= 0x40 && cp <= 0x7e) {
            state = Text
            if (!discard) screen.csi(Sequence(payload.toString, cp.toChar))
            // Consecutive REP commands have only one preceding graphic.
            screen.cancelRepeat()
          } else if (cp <= 0x3f) append(cp, 1024)
          else {
            screen.cancelRepeat()
            state = Text
          }
      }
  }

  private def escape(cp: Int): Unit = {
    if (cp != '[') screen.cancelRepeat()
    cp match {
      case '[' => begin(Csi)
      case ']' =>
        begin(Osc)
        allowCopy = focused && screen.osc52Write
      case 'P' => begin(Dcs)
      case '_' | '^' | 'X' => begin(Ignore)
      case n if n >= 0x20 && n <= 0x2f =>
        intermediate = n
        state = Intermediate
      case _ =>
        state = Text
        screen.escape(0, cp)
    }
  }
}

private[vt] final class Sequence(raw: String, val command: Char) {
  val prefix: Char =
    if (raw.nonEmpty && "<=>?".contains(raw.head)) raw.head else 0.toChar
  private val body = if (prefix == 0) raw else raw.tail
  private val (numbers, suffix) = body.span(c => c >= '0' && c <= ';')
  val intermediate: String = suffix

  private def number(text: String): Int =
    if (text.isEmpty) 0 else text.toIntOption.getOrElse(1000000).min(1000000)

  // Even a malformed colon group occupies one parameter.
  private val groups = numbers.split(";", -1)
  def hasSubparameters: Boolean = numbers.contains(':')
  val args: Array[Int] = groups.map { group =>
    if (command == 'm' && group.contains(':')) -1 else number(group)
  }
  def subparameters(index: Int): Array[Int] =
    groups(index).split(":", -1).map(number)

  def first: Int = args(0)
  def param(index: Int, default: Int = 1): Int =
    if (index >= args.length || args(index) == 0) default else args(index)
  def count: Int = param(0)
}
