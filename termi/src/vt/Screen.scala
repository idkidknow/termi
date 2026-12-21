package termi.vt

import scala.collection.mutable
import termi.{Clock, Version}
import termi.config.{Colors, Options}

private[termi] final case class View(
    visible: Int => Line,
    top: Long,
    x: Int,
    y: Int,
    cursorVisible: Boolean,
    shape: CursorShape,
    blink: Boolean,
    reverseVideo: Boolean,
    colors: Colors,
)

/** Only the event loop may mutate the screen. */
final class Screen(
    cols: Int,
    rows: Int,
    history: Int,
    defaultShape: CursorShape = CursorShape.Block,
    colors: Colors = Options.defaults.colors,
    private var linksEnabled: Boolean = true,
    defaultBlink: Boolean = false,
    private[vt] var osc52Write: Boolean = true,
    private[termi] var scrollDefault: Boolean = true,
    hasPointerShapes: Boolean = true,
) {
  private val primary = new Page(cols, rows, history)
  private[termi] lazy val shell = new ShellIntegration(primary)
  private var secondary = Option.empty[Page]
  private val parser = new Parser(this)
  private val tabs = mutable.BitSet.empty
  private var title = Option.empty[String]
  private var clipboardWrite = Option.empty[Array[Byte]]
  private var ringing = false
  private var cellWidth = 0
  private var cellHeight = 0
  private var resizeEvents = false
  private var scrollOverride = Option.empty[Boolean]
  def alternateScroll: Boolean = scrollOverride.getOrElse(scrollDefault)
  private lazy val linkBudget = new LinkBudget
  private var link = Option.empty[Link]
  private var pen = Style.default
  private var protectedText = false
  private var erase = Cell.empty
  private var region = Margins(0, 0, cols, rows)
  private var horizontalMargins = false
  private var origin = false
  private var autoWrap = true
  private var insert = false
  private var sets = CharacterSets()
  private var singleShift = -1
  private var lastGraphic = Cell.empty
  private val cluster = new Grapheme
  private var extended = true
  private var lead = -1
  private var undoWrap = Option.empty[() => Unit]
  private var overwritten = Option.empty[Line]

  val output = new Output
  private val theme = new Theme(colors, output)
  def palette: Array[Int] = theme.current.palette
  val reports = new Reports(output)
  var page = primary
  var generation = 0
  var visible = true
  private var preferredShape = defaultShape
  private var preferredBlink = defaultBlink
  private var requestedShape = Option.empty[CursorShape]
  private var requestedBlink = Option.empty[Boolean]
  def shape: CursorShape = requestedShape.getOrElse(preferredShape)
  def blink: Boolean = requestedBlink.getOrElse(preferredBlink)
  var reverseVideo = false
  def alternate: Boolean = page ne primary
  def cursorVisible: Boolean = visible && page.atBottom
  def mouseReporting: Boolean = reports.mouseMode != 0 && page.atBottom

  // The same read can release and resume synchronized output. Snapshot at DECSET.
  private var held = Option.empty[View]
  private var deadline = Long.MaxValue
  private[termi] def syncDeadline: Long = deadline
  private def view(rows: Int => Line): View =
    View(
      rows,
      page.top,
      page.x,
      page.y,
      cursorVisible,
      shape,
      blink,
      reverseVideo,
      theme.current,
    )
  private[termi] def display: View = held.getOrElse(view(page.visible))
  private[termi] def displayBlinking: Boolean =
    held.fold(blink && cursorVisible)(v => v.blink && v.cursorVisible)

  private def sync(on: Boolean): Unit = {
    if (on && held.isEmpty) {
      val rows =
        Array.tabulate(page.rows)(row => page.visible(row).snapshot(page.cols))
      held = Some(view(rows.apply))
      deadline = Clock.now() + 1000000000L
    } else if (!on) {
      held = None
      deadline = Long.MaxValue
    }
  }

  private[termi] def expireSync(now: Long): Boolean = {
    val expired = held.nonEmpty && now >= deadline
    if (expired) sync(false)
    expired
  }

  private final case class Saved(
      x: Int,
      y: Int,
      pending: Boolean,
      style: Style,
      protectedText: Boolean,
      cursor: Option[CursorShape],
      blink: Option[Boolean],
      shown: Boolean,
      relative: Boolean,
      wrap: Boolean,
      sets: CharacterSets,
  )
  private def snapshot = Saved(
    page.x,
    page.y,
    page.wrapPending,
    pen,
    protectedText,
    requestedShape,
    requestedBlink,
    visible,
    origin,
    autoWrap,
    sets,
  )
  private var mainSaved = snapshot
  private var altSaved = snapshot
  private var beforeAlt = Option.empty[Saved]
  resetTabs()

  def feed(bytes: Array[Byte], count: Int): Unit = parser.feed(bytes, count)

  private[termi] def configure(
      options: Options,
      hasClipboard: Boolean,
  ): Unit = {
    theme.configure(options.colors)
    preferredShape = options.cursor.shape
    preferredBlink = options.cursor.blink
    scrollDefault = options.mouse.alternateScroll
    linksEnabled = options.mouse.openLinks
    if (!linksEnabled) endLink()
    osc52Write = options.osc52Write && hasClipboard
    if (!osc52Write) {
      parser.cancelCopy()
      clipboardWrite = None
    }
    if (primary.history > options.scrolling.history) undoWrap = None
    primary.historyLimit(options.scrolling.history)
  }

  private[termi] def finishInput(): Unit = {
    parser.finish()
    cancelRepeat()
    sync(false)
  }

  def takeTitle(): Option[String] = {
    val pending = title
    title = None
    pending
  }

  private[termi] def focus(in: Boolean): Unit = {
    reports.focus(in)
    parser.focus(in)
    if (!in) clipboardWrite = None
  }

  private[vt] def copyToClipboard(bytes: Array[Byte]): Unit =
    clipboardWrite = Some(bytes)

  private[termi] def takeClipboardWrite(): Option[Array[Byte]] = {
    val pending = clipboardWrite
    clipboardWrite = None
    pending
  }

  def takeBell(): Boolean = {
    val pending = ringing
    ringing = false
    pending
  }

  def resize(
      width: Int,
      height: Int,
      cw: Int = cellWidth,
      ch: Int = cellHeight,
  ): Unit = {
    require(width >= 2 && height >= 1)
    require((cw > 0 && ch > 0) || (cw == 0 && ch == 0))
    val reflow = width != page.cols || height != page.rows
    if (!reflow && cw == cellWidth && ch == cellHeight) return
    cellWidth = cw
    cellHeight = ch
    if (reflow) resizePages(width, height)
    if (resizeEvents) reportResize()
  }

  private def resizePages(width: Int, height: Int): Unit = {
    sync(false)
    if (width > page.cols) tabs ++= (page.cols until width).filter(_ % 8 == 0)
    else tabs.filterInPlace(_ < width)
    primary.resize(width, height)
    secondary.foreach(_.resize(width, height))
    region = Margins(0, 0, width, height)
    // A resize can split a grapheme. Keep extending only if the lead still precedes the cursor.
    undoWrap = None
    overwritten = None
    if (lead >= 0) {
      lead = page.x + (if (page.wrapPending) 1 else 0) - lastGraphic.width
      if (lead < 0 || !(page.current(lead) eq lastGraphic)) cancelRepeat()
    }
    generation += 1
  }

  private def textHeight = page.rows * cellHeight
  private def textWidth = page.cols * cellWidth

  private def reportResize(): Unit =
    output.send(
      s"\u001b[48;${page.rows};${page.cols};$textHeight;${textWidth}t"
    )

  private def reportSize(request: Int): Unit = request match {
    case 14 if cellWidth > 0 =>
      output.send(s"\u001b[4;$textHeight;${textWidth}t")
    case 16 if cellWidth > 0 =>
      output.send(s"\u001b[6;$cellHeight;${cellWidth}t")
    case 18 => output.send(s"\u001b[8;${page.rows};${page.cols}t")
    case _ => ()
  }

  private def style(next: Style): Unit = {
    if (next.fg != pen.fg || next.bg != pen.bg)
      erase = Cell.erased(next.fg, next.bg)
    pen = next
  }

  private def save(): Unit =
    if (alternate) altSaved = snapshot else mainSaved = snapshot

  private def restore(saved: Saved, position: Boolean = true): Unit = {
    if (position) {
      page.move(saved.x, saved.y)
      page.wrapPending = saved.pending && page.x == rightEdge - 1
    }
    style(saved.style)
    protectedText = saved.protectedText
    requestedShape = saved.cursor
    requestedBlink = saved.blink
    visible = saved.shown
    origin = saved.relative
    autoWrap = saved.wrap
    sets = saved.sets
    singleShift = -1
  }

  private def restore(): Unit = restore(if (alternate) altSaved else mainSaved)

  private def switch(enter: Boolean, mode: Int): Unit = {
    if (alternate == enter) return
    generation += 1
    endLink()
    page.scroll(-page.history)
    if (enter) {
      if (mode == 1049) beforeAlt = Some(snapshot)
      val next = secondary.getOrElse(new Page(page.cols, page.rows, 0))
      secondary = Some(next)
      if (mode == 1049) next.clear(Cell.empty)
      next.move(page.x, page.y)
      page = next
    } else {
      if (mode == 1047) page.clear(Cell.empty)
      page = primary
      beforeAlt.foreach { saved =>
        restore(saved, position = false)
        // DECSET 1049 also saves the primary cursor for a later DECRC.
        mainSaved = snapshot
      }
      beforeAlt = None
    }
  }

  private def resetTabs(): Unit = {
    tabs.clear()
    tabs ++= 8.until(page.cols, 8)
  }

  private def reset(hard: Boolean): Unit = {
    sync(false)
    if (hard) {
      theme.reset()
      switch(false, 1049)
      secondary = None
      page.clear(Cell.empty)
      page.clearHistory()
      shell.reset()
      page.move(0, 0)
      resetTabs()
      generation += 1
    }
    region = Margins(0, 0, page.cols, page.rows)
    horizontalMargins = false
    endLink()
    origin = false
    autoWrap = true
    extended = true
    resizeEvents = false
    theme.subscribed = false
    scrollOverride = None
    insert = false
    visible = true
    requestedShape = None
    requestedBlink = None
    reverseVideo = false
    cancelRepeat()
    sets = CharacterSets()
    singleShift = -1
    reports.reset()
    primary.keyboard.reset()
    secondary.foreach(_.keyboard.reset())
    primary.pointer.reset()
    secondary.foreach(_.pointer.reset())
    style(Style.default)
    protectedText = false
    page.wrapPending = false
    mainSaved = snapshot.copy(x = 0, y = 0)
    altSaved = mainSaved
  }

  // With DECOM off, relative motion may start outside the margins.
  private def leftEdge: Int = if (page.x < region.left) 0 else region.left
  private def rightEdge: Int =
    if (page.x >= region.right) page.cols else region.right

  private def index(wrapped: Boolean, carriageReturn: Boolean): Unit = {
    page.wrapPending = false
    val start = leftEdge
    if (page.y == region.bottom - 1 && region.hasColumn(page.x))
      page.scrollRows(region, 1, erase)
    else if (page.y < page.rows - 1) page.y += 1
    if (carriageReturn) page.x = start
    page.current.continued = wrapped && region.fullWidth(page.cols)
  }

  private def reverseIndex(): Unit = {
    page.wrapPending = false
    if (page.y == region.top && region.hasColumn(page.x))
      page.scrollRows(region, -1, erase)
    else if (page.y > 0) page.y -= 1
  }

  private def tab(count: Int): Unit = {
    val start = page.x
    val step = count.sign
    val limit = if (step > 0) rightEdge - 1 else leftEdge
    var remaining = count.abs
    while (remaining > 0 && (limit - page.x) * step > 0) {
      page.x += step
      if (tabs.contains(page.x)) remaining -= 1
    }
    // A tab at the right edge preserves pending wrap.
    if (page.x != start) page.wrapPending = false
  }

  private[vt] def cancelRepeat(): Unit = {
    lastGraphic = Cell.empty
    lead = -1
    cluster.reset()
    undoWrap = None
    overwritten = None
  }

  private[vt] def print(code: Int): Unit = {
    val cp = sets.translate(code, singleShift)
    singleShift = -1
    if (cluster.push(cp, extended)) {
      undoWrap = None
      overwritten = None
      val cell = Cell.glyph(cp, cluster.width, pen, link, protectedText)
      lastGraphic = cell
      lead = -1
      if (cell.width > 0) put(cell, provisional = extended)
    } else if (cluster.retained) {
      val old = lastGraphic
      val cell = old.extend(cp, cluster.width)
      lastGraphic = cell
      if (cell.width > 0) {
        if (old.width == 0) put(cell) // Prepend followed by its base
        else if (cell.width != old.width) changeWidth(cell)
        else if (lead >= 0) page.current.put(lead, cell)
      }
    }
  }

  // A late selector must preserve attributes and neighbours displaced in insert mode.
  private def changeWidth(cell: Cell): Unit = {
    undoWrap match {
      case Some(restore) => restore()
      case None if lead >= 0 =>
        page.move(lead, page.y)
        overwritten match {
          case Some(row) => page.replaceCurrent(row)
          case None =>
            if (insert) page.current.shift(lead, rightEdge, -1, erase)
            else page.current.erase(lead, lead + 1, erase)
        }
      case _ => ()
    }
    undoWrap = None
    overwritten = None
    // A widened glyph can fail to fit with autowrap off. Its old lead is no longer valid.
    lead = -1
    put(cell)
  }

  private def put(cell: Cell, provisional: Boolean = false): Unit = {
    val width = cell.width
    if (page.wrapPending && autoWrap) index(true, true)
    val x = page.x
    val edge = rightEdge
    // A late variation selector can change the width and even undo a scroll.
    if (
      provisional && width == 2 &&
      (x + 2 > edge || insert || (page.current(x + 1) ne Cell.empty)) && Emoji
        .variant(cell.code)
    ) {
      if (x + 2 > edge && autoWrap) undoWrap = Some(page.beforeWrap(region))
      else if (x + 2 <= edge)
        overwritten = Some(page.current.snapshot(page.cols))
    }
    if (
      provisional && width == 1 && x + 1 == edge && !autoWrap && Emoji.variant(
        cell.code
      )
    )
      overwritten = Some(page.current.snapshot(page.cols))
    if (x + width > edge) {
      if (!autoWrap) return
      page.current.erase(x, edge, erase)
      page.current.padding = region.fullWidth(page.cols)
      index(true, true)
    }
    val line = page.current
    val limit = rightEdge
    if (page.x + width > limit) return
    if (insert) line.shift(page.x, limit, width, erase)
    lead = page.x
    line.put(lead, cell)
    lastGraphic = cell
    page.x += width
    page.wrapPending = page.x == limit && autoWrap
    if (page.x == limit) page.x -= 1
  }

  private[vt] def control(cp: Int): Unit = cp match {
    case 7 => ringing = true
    case 8 => horizontal(-1)
    case 9 => tab(1)
    case 10 | 11 | 12 => index(false, reports.newline)
    case 13 => page.move(leftEdge, page.y)
    case 14 => sets = sets.copy(active = 1)
    case 15 => sets = sets.copy(active = 0)
    case _ => ()
  }

  private[vt] def escape(intermediate: Int, cp: Int): Unit =
    intermediate match {
      case '(' | ')' | '*' | '+' =>
        sets = sets.designate(intermediate - '(', cp)
      case '#' if cp == '8' =>
        page.clear(Cell.glyph('E', 1, pen, None))
      case 0 =>
        cp match {
          case '6' => horizontalIndex(-1)
          case '9' => horizontalIndex(1)
          case '7' => save()
          case '8' => restore()
          case '=' => reports.applicationKeypad = true
          case '>' => reports.applicationKeypad = false
          case 'D' => index(false, false)
          case 'E' => index(false, true)
          case 'H' => tabs += page.x
          case 'M' => reverseIndex()
          case 'N' => singleShift = 2
          case 'O' => singleShift = 3
          case 'n' => sets = sets.copy(active = 2)
          case 'o' => sets = sets.copy(active = 3)
          case 'Z' => attributes()
          case 'c' => reset(true)
          case _ => ()
        }
      case _ => ()
    }

  private def column(n: Int): Int =
    if (origin) (n + region.left).min(region.right - 1) else n
  private def row(n: Int): Int =
    if (origin) (n + region.top).min(region.bottom - 1) else n

  private def home(col: Int = 0, line: Int = 0): Unit =
    page.move(column(col), row(line))

  private def vertical(n: Int): Unit = {
    val y = page.y
    val next = y + n
    if (region.hasRow(y))
      page.move(page.x, next.max(region.top).min(region.bottom - 1))
    else page.move(page.x, next)
  }

  private def horizontal(n: Int): Unit =
    page.move((page.x + n).max(leftEdge).min(rightEdge - 1), page.y)

  private def setMargins(s: Sequence, vertical: Boolean): Unit = {
    val size = if (vertical) page.rows else page.cols
    val start = s.count - 1
    val end = s.param(1, size)
    if (start < end - 1 && end <= size) {
      region =
        if (vertical) region.copy(top = start, bottom = end)
        else region.copy(left = start, right = end)
      home()
    }
  }

  private def columns(from: Int, amount: Int): Unit = {
    if (region.contains(page.x, page.y))
      (region.top until region.bottom).foreach { row =>
        val line = page(row)
        line.shift(from, region.right, amount, erase)
      }
  }

  private def horizontalIndex(direction: Int): Unit = {
    val edge =
      if (direction < 0) region.left
      else region.right - 1
    if (page.x == edge && region.hasRow(page.y))
      columns(region.left, -direction)
    else page.move(page.x + direction, page.y)
  }

  private def eraseLine(mode: Int, selective: Boolean): Unit = {
    page.wrapPending = false
    mode match {
      case 0 => page.current.erase(page.x, page.cols, erase, selective)
      case 1 => page.current.erase(0, page.x + 1, erase, selective)
      case 2 =>
        page.current.erase(0, page.cols, erase, selective)
        if (!selective || page.current.used == 0) page.current.continued = false
      case _ => ()
    }
  }

  private def eraseDisplay(mode: Int, selective: Boolean): Unit = {
    page.wrapPending = false
    mode match {
      case 0 =>
        eraseLine(0, selective)
        (page.y + 1 until page.rows).foreach(row =>
          page(row).clear(erase, selective)
        )
      case 1 =>
        (0 until page.y).foreach(row => page(row).clear(erase, selective))
        eraseLine(1, selective)
      case 2 => page.clear(erase, selective)
      case 3 =>
        page.clearHistory()
        generation += 1
      case _ => ()
    }
  }

  private def setMode(privateMode: Boolean, mode: Int, on: Boolean): Unit = {
    if (!privateMode) mode match {
      case 4 => insert = on
      case 20 => reports.newline = on
      case _ => ()
    }
    else
      mode match {
        case 1 => reports.applicationCursor = on
        case 5 => reverseVideo = on
        case 6 =>
          origin = on
          home()
        case 7 =>
          autoWrap = on
          page.wrapPending = false
        case 12 => requestedBlink = Some(on)
        case 25 => visible = on
        case 47 | 1047 | 1049 => switch(on, mode)
        case 66 => reports.applicationKeypad = on
        case 69 =>
          horizontalMargins = on
          if (!on) region = region.copy(left = 0, right = page.cols)
        case 1048 => if (on) save() else restore()
        case 9 | 1000 | 1002 | 1003 =>
          if (on || reports.mouseMode == mode)
            reports.mouseMode = if (on) mode else 0
        case 1004 => reports.focusEvents = on
        case 1007 => scrollOverride = Some(on)
        case 1005 | 1006 | 1015 | 1016 =>
          if (on || reports.mouseFormat == mode)
            reports.mouseFormat = if (on) mode else 0
        case 2004 => reports.bracketedPaste = on
        case 2026 => sync(on)
        case 2027 => extended = on
        case 2031 => theme.subscribed = on
        case 2048 =>
          resizeEvents = on
          if (on) reportResize()
        case _ => ()
      }
  }

  private def queryMode(privateMode: Boolean, mode: Int): Unit = {
    def value(enabled: Boolean) = if (enabled) 1 else 2
    val answer =
      if (!privateMode) mode match {
        case 4 => value(insert)
        case 20 => value(reports.newline)
        case _ => 0
      }
      else
        mode match {
          case 1 => value(reports.applicationCursor)
          case 5 => value(reverseVideo)
          case 6 => value(origin)
          case 7 => value(autoWrap)
          case 12 => value(blink)
          case 25 => value(visible)
          case 47 | 1047 | 1049 => value(alternate)
          case 66 => value(reports.applicationKeypad)
          case 69 => value(horizontalMargins)
          case 9 | 1000 | 1002 | 1003 => value(reports.mouseMode == mode)
          case 1004 => value(reports.focusEvents)
          case 1007 => value(alternateScroll)
          case 1005 | 1006 | 1015 | 1016 => value(reports.mouseFormat == mode)
          case 2004 => value(reports.bracketedPaste)
          case 2026 => value(held.nonEmpty)
          case 2027 => value(extended)
          case 2031 => value(theme.subscribed)
          case 2048 => value(resizeEvents)
          case _ => 0
        }
    val prefix = if (privateMode) "?" else ""
    output.send(s"\u001b[$prefix$mode;$answer$$y")
  }

  private def attributes(): Unit = output.send("\u001b[?1;2c")

  private def status(privateMode: Boolean, which: Int): Unit = which match {
    case 5 => output.send(if (privateMode) "\u001b[?0n" else "\u001b[0n")
    case 6 =>
      val row = page.y + 1 - (if (origin) region.top else 0)
      val col = page.x + 1 - (if (origin) region.left else 0)
      output.send(
        if (privateMode) s"\u001b[?$row;$col;1R" else s"\u001b[$row;${col}R"
      )
    case 996 if privateMode => theme.report()
    case _ => ()
  }

  private[vt] def csi(s: Sequence): Unit = {
    if (s.command != 'm' && s.hasSubparameters) return
    val privateMode = s.prefix == '?'
    val n = s.count
    if (s.command == 'u' && s.prefix != 0 && s.intermediate.isEmpty)
      page.keyboard.update(s, output)
    else if (s.prefix == '>' && s.command == 'c') output.send("\u001b[>0;1;0c")
    else if (s.prefix == '>' && s.command == 'q')
      output.send(s"\u001bP>|termi $Version\u001b\\")
    else if (s.prefix == 0 || privateMode) {
      (s.intermediate, s.command) match {
        case ("", 'h' | 'l') =>
          s.args.foreach(setMode(privateMode, _, s.command == 'h'))
        case ("$", 'p') => queryMode(privateMode, s.first)
        case ("", 'n') => status(privateMode, s.first)
        case ("", 'J') => eraseDisplay(s.first, privateMode)
        case ("", 'K') => eraseLine(s.first, privateMode)
        case _ if privateMode => ()
        case ("!", 'p') => reset(false)
        case ("'", '}') => columns(page.x, n)
        case ("'", '~') => columns(page.x, -n)
        case (" ", '@') => columns(region.left, -n)
        case (" ", 'A') => columns(region.left, n)
        case ("\"", 'q') if s.first <= 2 => protectedText = s.first == 1
        case (" ", 'q') if s.first <= 6 =>
          requestedBlink = Option.when(s.first != 0)(s.first % 2 == 1)
          requestedShape = s.first match {
            case 1 | 2 => Some(CursorShape.Block)
            case 3 | 4 => Some(CursorShape.Underline)
            case 5 | 6 => Some(CursorShape.Beam)
            case _ => None
          }
        case ("", _) => plainCsi(s, n)
        case _ => ()
      }
    }
  }

  private def plainCsi(s: Sequence, n: Int): Unit = {
    s.command match {
      case 'A' | 'k' => vertical(-n)
      case 'B' | 'e' => vertical(n)
      case 'C' | 'a' => horizontal(n)
      case 'D' | 'j' => horizontal(-n)
      case 'E' | 'F' =>
        vertical(if (s.command == 'E') n else -n)
        page.x = leftEdge
      case 'G' | '`' => page.move(column(n - 1), page.y)
      case 'H' | 'f' => home(s.param(1) - 1, n - 1)
      case 'I' => tab(n)
      case 'Z' => tab(-n)
      case 'd' => page.move(page.x, row(n - 1))
      case 'g' if s.first == 0 => tabs -= page.x
      case 'g' if s.first == 3 || s.first == 5 => tabs.clear()
      case 'L' | 'M' if region.contains(page.x, page.y) =>
        page.scrollRows(
          region.copy(top = page.y),
          if (s.command == 'L') -n else n,
          erase,
        )
        page.wrapPending = false
      case 'P' | '@' if region.contains(page.x, page.y) =>
        page.current.shift(
          page.x,
          rightEdge,
          if (s.command == '@') n else -n,
          erase,
        )
      case 'S' => page.scrollRows(region, n, erase)
      case 'T' => page.scrollRows(region, -n, erase)
      case 'X' =>
        page.current.erase(page.x, (page.x + n).min(rightEdge), erase)
      case 'b' if !lastGraphic.blank && lastGraphic.width > 0 =>
        (0 until n.min(page.cols * page.rows)).foreach(_ => put(lastGraphic))
      case 'c' if s.first == 0 => attributes()
      case 'm' => style(Rendition(pen, s))
      case 'r' => setMargins(s, vertical = true)
      case 's' if horizontalMargins => setMargins(s, vertical = false)
      case 's' if s.first == 0 && s.args.length == 1 => save()
      case 'u' => restore()
      case 't' if s.args.length == 1 => reportSize(s.first)
      case _ => ()
    }
  }

  private[vt] def endLink(): Unit = link = None

  private def openLink(body: String): Unit = {
    endLink()
    val split = body.indexOf(';')
    if (
      linksEnabled && split >= 0 && body
        .getBytes(java.nio.charset.StandardCharsets.UTF_8)
        .length <= LinkUri.maxBytes
    ) {
      val params = body.substring(0, split).split(':')
      val id =
        params.find(_.startsWith("id=")).map(_.drop(3)).filter(_.nonEmpty)
      link = LinkUri
        .parse(body.substring(split + 1))
        .flatMap(linkBudget.create(_, id))
    }
  }

  private[vt] def osc(payload: String, terminator: String): Unit = {
    val split = payload.indexOf(';')
    if (split < 0) return theme.osc(payload, "", terminator)
    val body = payload.substring(split + 1)
    payload.substring(0, split) match {
      case "0" | "2" =>
        val end = body.length.min(1024)
        val splitPair =
          end > 0 && Character.isHighSurrogate(body.charAt(end - 1))
        title = Some(body.take(if (splitPair) end - 1 else end))
      case "7" if !alternate => shell.report(body)
      case "8" => openLink(body)
      case "22" if hasPointerShapes => page.pointer.update(body, output)
      case "133" if !alternate =>
        shell.receive(
          body, {
            if (page.x != leftEdge || page.wrapPending) index(false, true)
          },
        )
      case which => theme.osc(which, body, terminator)
    }
  }

  private[vt] def dcs(payload: String): Unit =
    if (payload.startsWith("+q"))
      Termcap.query(payload.drop(2), osc52Write, output)
    else if (payload.startsWith("$q")) {
      val result = payload.drop(2) match {
        case "m" => "1$r" + Rendition.describe(pen)
        case "s" => s"1$$r${region.left + 1};${region.right}s"
        case "\"q" => if (protectedText) "1$r1\"q" else "1$r2\"q"
        case "r" => s"1$$r${region.top + 1};${region.bottom}r"
        case " q" =>
          val n = shape match {
            case CursorShape.Beam => 6
            case CursorShape.Underline => 4
            case _ => 2
          }
          s"1$$r${if (blink) n - 1 else n} q"
        case _ => "0$r"
      }
      output.send("\u001bP" + result + "\u001b\\")
    }
}
