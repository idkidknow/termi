package termi

import cats.effect.{IO, Resource}
import termi.config.Options
import termi.vt.{CommandOutput, Hover, Screen, View}

final class Terminal(
    val screen: Screen,
    val child: Child,
    initialGrid: Grid,
    initial: Options,
    hasClipboard: Boolean,
    initialNotices: List[Notice],
) {
  private var current = initial
  def options: Options = current
  private var dimensions = initialGrid
  def grid: Grid = dimensions
  def grid_=(next: Grid): Unit = {
    dimensions = next
    layoutNotice()
  }
  screen.resize(grid.cols, grid.rows, grid.cw, grid.ch)
  var hover = Option.empty[Hover]
  var revision = 0L
  private val buffer = new Array[Byte](65536)
  var dirty = true
  // Keep only the latest failure of each kind. Fixing the config must not
  // dismiss an unrelated failure or bring back a stale message.
  private var notices = initialNotices
  private var banner = Option.empty[Notice.Banner]
  layoutNotice()
  private[termi] def notice: Option[Notice.Banner] = banner

  private def layoutNotice(): Unit = {
    banner = notices.headOption.map(_.layout(grid.cols, grid.rows))
    dirty = true
  }

  private[termi] def warn(n: Notice): IO[Unit] = n.log.map { _ =>
    notices = n :: notices.filterNot(_.source == n.source)
    layoutNotice()
  }

  private[termi] def clearNotice(source: Notice.Source): Unit = {
    if (notices.exists(_.source == source)) {
      notices = notices.filterNot(_.source == source)
      layoutNotice()
    }
  }

  def dismissNotice(): Unit =
    notices.headOption.foreach(n => clearNotice(n.source))

  // OSC 52 has no input serial of its own. Only retain one during keyboard focus.
  var focusSerial = Option.empty[Int]
  def focused: Boolean = focusSerial.isDefined
  private[termi] def display: View = {
    val view = screen.display
    if (focused) view else view.copy(shape = options.cursor.unfocused)
  }
  var cursorOn = true
  var cursorDeadline = Long.MaxValue

  private def blinking: Boolean =
    focused && preedit.isEmpty && screen.displayBlinking

  private def resetCursor(): Unit = {
    if (!cursorOn) dirty = true
    cursorOn = true
    cursorDeadline =
      if (blinking) Clock.now() + options.cursor.intervalMs * 1000000L
      else Long.MaxValue
  }

  def tickCursor(): Unit = {
    if (!blinking) {
      if (cursorDeadline != Long.MaxValue) resetCursor()
    } else if (cursorDeadline == Long.MaxValue) resetCursor()
    else if (Clock.now() >= cursorDeadline) {
      cursorOn = !cursorOn
      cursorDeadline = Clock.now() + options.cursor.intervalMs * 1000000L
      dirty = true
    }
  }

  var flashUntil = 0L
  var preedit = ""
  // A silent child still needs a mapped window after the initial wait.
  val firstDeadline = Clock.now() + 5000000L
  var firstOutput = true
  var eof = false
  // Ordered, inclusive cell indices in the whole buffer, independent of scrolling.
  var anchor = -1L
  var tip = -1L
  def top: Long = screen.page.top
  def origin: Long = top * grid.cols
  private var selectionGeneration = 0
  private var selectedOutput = Option.empty[CommandOutput]

  def scroll(n: Int): Boolean = {
    val moved = screen.page.scroll(n)
    if (moved) {
      dirty = true
      revision += 1
    }
    moved
  }
  def bottom(): Unit = scroll(-options.scrolling.history)

  def onInput(): Unit = {
    if (options.scrolling.onInput) {
      bottom()
      if (anchor >= 0) clearSelection()
    }
    if (blinking) resetCursor()
  }

  def clearSelection(): Unit = {
    selectedOutput = None
    anchor = -1
    tip = -1
    dirty = true
  }

  def select(start: Long, end: Long): Unit = {
    selectedOutput = None
    selectionGeneration = screen.generation
    anchor = start
    tip = end
    dirty = true
  }

  def selectOutput(cell: Long): Boolean = {
    val cols = grid.cols
    !screen.alternate && screen.shell
      .outputAt(cell / cols, (cell % cols).toInt)
      .exists { span =>
        // Older rows may be wider than the viewport. Copy them at their original width.
        select(
          span.firstRow * cols + span.firstCol.min(cols),
          span.lastRow * cols + span.endCol.min(cols) - 1,
        )
        selectedOutput = Some(span)
        true
      }
  }

  private def trimSelection(): Unit = if (anchor >= 0) {
    val first = screen.page.first * grid.cols
    if (selectionGeneration != screen.generation || tip < first)
      clearSelection()
    else if (anchor < first) anchor = first
  }

  def configure(next: Options): Unit = {
    val old = current
    current = next
    screen.configure(next, hasClipboard)
    if (next.cursor != old.cursor.copy(animationMs = next.cursor.animationMs))
      resetCursor()
    if (next.bellMs == 0) flashUntil = 0L
    trimSelection()
    revision += 1
    dirty = true
  }

  def selection: String =
    selectedOutput.fold(screen.page.selection(anchor, tip))(_.text(screen.page))

  def text(s: String, paste: Boolean = false): Unit = {
    if (s.nonEmpty) {
      onInput()
      screen.reports.text(s, paste)
    }
  }

  def flush(): Boolean = screen.output.flush { (bytes, offset, length) =>
    Descriptors.write(child.fd, bytes, offset, length)
  }

  def read(timings: Timings): Unit = {
    // Bound each turn so continuous output cannot starve input or frame callbacks.
    var total = 0
    var n = 1
    while (n > 0 && total < buffer.length * 4) {
      n = Descriptors.read(child.fd, buffer)
      if (n > 0) {
        if (firstOutput) {
          firstOutput = false
          timings.mark("first-output")
        }
        val previous = screen.syncDeadline
        screen.feed(buffer, n)
        if (previous == Long.MaxValue || previous != screen.syncDeadline)
          dirty = true
        total += n
      }
    }
    if (n == -1) {
      screen.finishInput()
      dirty = true
      eof = true
    }
    if (total > 0) {
      revision += 1
      if (options.scrolling.onOutput) bottom()
      trimSelection()
    }
    if (screen.takeBell() && options.bellMs > 0)
      flashUntil = Clock.now() + options.bellMs * 1000000L
  }
}

object Terminal {
  def open(
      grid: Grid,
      options: Options,
      timings: Timings,
      hasClipboard: Boolean,
      hasPointerShapes: Boolean,
      notices: List[Notice],
  ) = for {
    child <- Processes.shell(options, grid)
    _ <- Resource.eval(IO(timings.mark("pty")))
    screen = new Screen(
      grid.cols,
      grid.rows,
      options.scrolling.history,
      options.cursor.shape,
      options.colors,
      options.mouse.openLinks,
      options.cursor.blink,
      osc52Write = options.osc52Write && hasClipboard,
      scrollDefault = options.mouse.alternateScroll,
      hasPointerShapes = hasPointerShapes,
    )
  } yield new Terminal(screen, child, grid, options, hasClipboard, notices)
}
