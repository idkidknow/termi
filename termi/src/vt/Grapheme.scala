package termi.vt

import scala.scalanative.unsafe.*
import termi.bindings.Utf8proc.*

/** UAX #29 state spans PTY reads, including regional-indicator parity and ZWJ
 *  context.
 */
private[termi] final class Grapheme {
  private var previous = -1
  private var state = 0
  private var first = 0
  private var count = 0
  private var columns = 0

  def width: Int = columns
  def retained: Boolean = count <= Grapheme.limit
  def reset(): Unit = previous = -1

  private def boundary(cp: Int): Boolean = {
    val p = stackalloc[Int]()
    !p = state
    val split = utf8proc_grapheme_break_stateful(previous, cp, p)
    state = !p
    split
  }

  /** Return true at the start of a new grapheme. */
  def push(cp: Int, extended: Boolean = true): Boolean = {
    val w = if (cp >= 32 && cp < 127) 1 else utf8proc_charwidth(cp)
    val start = previous < 0 ||
      (if (!extended) w > 0
       else if (previous >= 32 && previous < 127 && cp >= 32 && cp < 127) true
       else boundary(cp))
    if (start) {
      state = 0
      first = cp
      count = 1
      columns = w
    } else if (retained) {
      count += 1
      if (retained && extended) {
        if (
          count == 2 && (cp == 0xfe0e || cp == 0xfe0f) && Emoji.variant(first)
        )
          columns = if (cp == 0xfe0f) 2 else 1
        else if (
          cp >= 0x1f1e6 && cp <= 0x1f1ff && previous >= 0x1f1e6 && previous <= 0x1f1ff
        )
          columns = 2
        else if (
          cp == 0x20e3 && (first == '#' || first == '*' || first >= '0' && first <= '9')
        )
          columns = 2
        else if (cp >= 0x1f3fb && cp <= 0x1f3ff) {
          if (Emoji.modifierBase(first)) columns = 2
        } else columns = columns.max(w)
      }
    }
    previous = cp
    start
  }
}

private[termi] object Grapheme {
  // Keep segmenting after the storage limit so excess marks stay in this cluster.
  val limit = 64

  def cells(text: String): Iterator[Cell] = new Iterator[Cell] {
    private val boundary = new Grapheme
    private var offset = 0
    private var pending = Cell.empty
    private var ready = read()

    private def read(): Cell = {
      while (offset < text.length) {
        val cp = text.codePointAt(offset)
        offset += Character.charCount(cp)
        if (boundary.push(cp)) {
          val done = pending
          pending = Cell(cp, boundary.width)
          if (done.width > 0 && !done.blank) return done
        } else if (boundary.retained)
          pending = pending.extend(cp, boundary.width)
      }
      val done = pending
      pending = Cell.empty
      done
    }
    def hasNext: Boolean = ready.width > 0 && !ready.blank
    def next(): Cell = {
      if (!hasNext) throw new NoSuchElementException
      val cell = ready
      ready = read()
      cell
    }
  }
}
