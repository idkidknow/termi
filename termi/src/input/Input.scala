package termi.input

import cats.effect.{FiberIO, IO, Resource}
import cats.effect.std.{NonEmptyHotswap, Queue, Supervisor}
import cats.syntax.all.*
import termi.{Clock, Notice, Processes, Ready, Terminal, W, Window}
import termi.config.{Action, Options}
import termi.input.Keys.*
import termi.vt.{KeyboardMode, LinkUri, PointerShape}
import wayland4s.cats.client.protocol.*
import wayland4s.protocols.cats.client.wp.cursor_shape.v1.*
import wayland4s.protocols.cats.client.xdg.shell.*

final class Input(
    win: Window,
    term: Terminal,
    clipboard: Clipboard,
    xkb: Keyboard,
    supervisor: Supervisor[IO],
    linkExits: Queue[IO, Either[Throwable, Int]],
    keyboard: NonEmptyHotswap[IO, Option[W[WlKeyboard]]],
    pointer: NonEmptyHotswap[IO, Option[Option[W[WpCursorShapeDeviceV1]]]],
) {
  private def options = term.options
  private val ime = new Ime(win, term)
  private val links = new LinkDetection(supervisor)
  private var openers = 0
  private var nextExit = Option.empty[FiberIO[Either[Throwable, Int]]]
  private var shortcutMods = 0
  private def modifiers = shortcutMods & ~Super

  // Only keys delivered to the child may generate release events.
  private val pressed =
    scala.collection.mutable.Map.empty[Int, (KeyboardMode, KittyKeys.Key)]
  private var rate = 25
  private var delay = 500
  private var repeat = -1
  private var next = Long.MaxValue
  private var hasKeyboard = false
  private var hasPointer = false

  private final case class LinkPress(
      cell: Int,
      revision: Long,
      uri: Option[LinkUri],
  )

  private final case class LeftPress(
      generation: Int,
      row: Long,
      column: Double,
      y: Double,
      link: Option[LinkPress],
  ) {
    var dragging = false
    var top = term.top
    def startDrag(): Unit = {
      dragging = true
      lastCell = -1 // A drag must not count towards a double click.
    }
  }

  private var leftPress = Option.empty[LeftPress]
  private var noticeButtons = 0
  private var scrollAt = Long.MaxValue
  private var scrollDirection = 0
  private var pointerX = 0.0
  private var pointerY = 0.0
  private var enterSerial = Option.empty[Int]
  private var lastShape = Option.empty[PointerShape]
  private def hovering: Boolean = term.hover.isDefined
  private def pointerCell: Int = term.grid.index(pointerX, pointerY)
  private var lastClick = 0
  private var lastCell = -1L
  private var clicks = 0
  private var wheel = 0.0
  var size = options.font.size

  def configure(next: Options): Unit = {
    if (
      next.keyboard != options.keyboard || next.keybindings != options.keybindings
    )
      stopRepeat()
    if (
      next.mouse != options.mouse || next.scrolling.history < options.scrolling.history
    )
      cancelPress()
    if (next.font.size != options.font.size) size = next.font.size
  }

  private def changeSize(px: Int): IO[Unit] = IO { size = px.max(6).min(64) }

  // Passing an empty copy action through can turn Ctrl+Shift+D into shell EOF.
  private def available(action: Action): Boolean = action match {
    case Action.PreviousPrompt | Action.NextPrompt | Action.PreviousFailure =>
      !term.screen.alternate && term.screen.shell.hasMarks
    case Action.CopyLastOutput | Action.CopyDirectory => !term.screen.alternate
    case _ => true
  }

  private def press(serial: Int, key: Int, repeating: Boolean): IO[Unit] =
    IO.defer {
      if (!repeating) pressed.remove(key)
      val sym = xkb.symbol(key)
      options.keybindings.lookup(sym, shortcutMods).filter(available) match {
        case Some(action) => shortcut(action, serial, repeating)
        case None => IO(sendKey(key, sym, repeating))
      }
    }

  private def shortcut(
      action: Action,
      serial: Int,
      repeating: Boolean,
  ): IO[Unit] = {
    def once(run: => IO[Unit]) = if (repeating) IO.unit else run
    action match {
      case Action.Copy => once(clipboard.copy(serial))
      case Action.Paste => once(clipboard.paste)
      case Action.PageUp => IO(term.scroll((term.grid.rows - 1).max(1)))
      case Action.PageDown =>
        IO(term.scroll(-(term.grid.rows - 1).max(1)))
      case Action.Top => IO(term.scroll(options.scrolling.history))
      case Action.Bottom => IO(term.bottom())
      case Action.PreviousPrompt =>
        IO(term.scroll(term.screen.shell.promptDelta(false)))
      case Action.NextPrompt =>
        IO(term.scroll(term.screen.shell.promptDelta(true)))
      case Action.PreviousFailure =>
        IO(term.scroll(term.screen.shell.promptDelta(false, failed = true)))
      case Action.CopyLastOutput =>
        once(
          clipboard.copy(
            serial,
            term.screen.shell.lastOutput.fold("")(_.text(term.screen.page)),
          )
        )
      case Action.CopyDirectory =>
        once(
          clipboard.copy(serial, term.screen.shell.directory.fold("")(_.path))
        )
      case Action.ZoomIn => changeSize(size + 1)
      case Action.ZoomOut => changeSize(size - 1)
      case Action.ResetZoom => changeSize(options.font.size)
      case Action.Fullscreen =>
        once {
          win.fullscreen = !win.fullscreen
          if (win.fullscreen) win.top.setFullscreen(None)
          else win.top.unsetFullscreen
        }
    }
  }

  private def sendKey(key: Int, sym: Int, repeating: Boolean): Unit = {
    val mode = term.screen.page.keyboard
    if (mode.flags == 0) {
      val mods =
        if (options.keyboard.altSendsEscape) modifiers
        else modifiers & ~Alt
      Keys.send(term, sym, mods)
    } else if (sym != 0) {
      val stroke = xkb.kittyKey(key, sym)
      val event =
        if (repeating) KittyKeys.Event.Repeat else KittyKeys.Event.Press
      val mods = shortcutMods | xkb.lockMods | stroke.modifier
      val bytes = KittyKeys.encode(
        term.screen.reports,
        mode.flags,
        stroke,
        mods,
        event,
      )
      val reportRelease = (mode.flags & KittyKeys.Events) != 0
      if (!repeating && reportRelease && bytes.startsWith("\u001b["))
        pressed(key) = (mode, stroke)
      term.text(bytes)
    }
  }

  private def release(key: Int): Unit = {
    if (repeat == key) stopRepeat()
    pressed.remove(key).foreach { case (mode, stroke) =>
      if (
        (mode eq term.screen.page.keyboard) && (mode.flags & KittyKeys.Events) != 0
      ) {
        val mods = shortcutMods | xkb.lockMods
        val after =
          if (
            stroke.modifier == 0 || pressed.valuesIterator.exists(
              _._2.modifier == stroke.modifier
            )
          ) mods
          else mods & ~stroke.modifier
        term.screen.output.send(
          KittyKeys.encode(
            term.screen.reports,
            mode.flags,
            stroke,
            after,
            KittyKeys.Event.Release,
          )
        )
      }
    }
  }

  private def stopRepeat(): Unit = {
    repeat = -1
    next = Long.MaxValue
  }

  private def resetKeyboard(): Unit = {
    stopRepeat()
    pressed.clear()
    shortcutMods = 0
  }

  private def focus(serial: Option[Int]): Unit = {
    term.focusSerial = serial
    term.dirty = true
    term.screen.focus(term.focused)
    if (!term.focused) resetKeyboard()
  }

  private val keys = WlKeyboard.events[IO].collect {
    case (
          _,
          WlKeyboard.Event.Keymap(WlKeyboard.KeymapFormat.XkbV1, fd, length),
        ) =>
      fd.use(n => xkb.keymap(n, length)) *> IO(resetKeyboard())
    case (
          _,
          WlKeyboard.Event.Modifiers(_, depressed, latched, locked, group),
        ) =>
      IO { shortcutMods = xkb.modifiers(depressed, latched, locked, group) }
    case (_, WlKeyboard.Event.RepeatInfo(r, d)) =>
      IO {
        rate = r.max(0).min(1000)
        delay = d.max(0)
        if (rate == 0) stopRepeat()
      }
    case (_, WlKeyboard.Event.Enter(serial, _, _)) => IO(focus(Some(serial)))
    case (_, WlKeyboard.Event.Leave(_, _)) => IO(focus(None))
    case (_, WlKeyboard.Event.Key(serial, _, key, state)) =>
      if (state == WlKeyboard.KeyState.Pressed) IO {
        if (term.focused) term.focusSerial = Some(serial)
        if (options.keyboard.repeat && rate > 0 && xkb.repeats(key)) {
          repeat = key
          next = Clock.now() + delay * 1000000L
        }
      } *> press(serial, key, false)
      else IO(release(key))
  }

  private def reporting: Boolean =
    term.screen.mouseReporting && (modifiers & Shift) == 0

  private def onNotice: Boolean = term.notice.exists { banner =>
    val g = term.grid
    val row = g.row(pointerY) - banner.row(g.rows, term.screen.display.y)
    row >= 0 && row < banner.lines.size && g.contains(pointerX, pointerY)
  }

  private def linkCell: Int =
    if (
      options.mouse.openLinks && term.screen.syncDeadline == Long.MaxValue &&
      enterSerial.nonEmpty && !reporting &&
      term.grid.contains(pointerX, pointerY) && !onNotice
    ) pointerCell
    else -1

  def await(events: IO[Int]): IO[Int] = nextExit match {
    case None => links.await(events)
    case Some(waiter) =>
      // The waiter keeps its result if a simultaneous display event wins.
      IO.race(waiter.join, links.await(events))
        .map(_.fold(_ => Ready.LinkExit, identity))
  }

  private def hover: IO[Unit] = IO.defer {
    val cell =
      if (leftPress.exists(p => p.dragging || p.link.isEmpty)) -1 else linkCell
    val page = term.screen.page
    links
      .update(page, term.revision, cell, options.mouse.linkPrefixes)
      .flatMap { open =>
        val next = links.at(page, term.revision, cell)
        if (term.hover != next) {
          term.dirty = true
          term.hover = next
        }
        open.traverse_(openLink) *> pointerShape
      }
  }

  private def pointerShape: IO[Unit] = {
    val shape =
      if (hovering || onNotice) PointerShape.Pointer
      else if (leftPress.isDefined || (modifiers & Shift) != 0)
        PointerShape.Text
      else term.screen.page.pointer.current.getOrElse(PointerShape.Text)
    enterSerial match {
      case Some(serial) if !lastShape.contains(shape) =>
        lastShape = Some(shape)
        pointer.get.use(
          _.flatten.traverse_(_.setShape(serial, Input.nativeShape(shape)))
        )
      case _ => IO.unit
    }
  }

  private def leave(): Unit = {
    enterSerial = None
    lastShape = None
    noticeButtons = 0
    cancelPress()
  }

  private def ctrlLink(): Option[LinkPress] = {
    val cell = linkCell
    if ((modifiers & Ctrl) == 0 || cell < 0) None
    else {
      val page = term.screen.page
      val uri = links.at(page, term.revision, cell).map(_.uri)
      Option.when(
        uri.isDefined || (options.mouse.linkPrefixes.nonEmpty &&
          links.needsScan(page, term.revision, cell))
      )(LinkPress(cell, term.revision, uri))
    }
  }

  private def releaseLink(press: LinkPress): IO[Unit] = {
    val cell = linkCell
    if ((modifiers & Ctrl) == 0 || cell < 0 || press.revision != term.revision)
      IO.unit
    else
      press.uri match {
        case Some(uri) =>
          links
            .at(term.screen.page, term.revision, cell)
            .filter(_.uri == uri)
            .traverse_(h => openLink(h.uri))
        case None => IO(links.deferClick(press.revision, press.cell, cell))
      }
  }

  private def listenForExit: IO[Unit] =
    if (openers == 0 || nextExit.isDefined) IO.unit
    else supervisor.supervise(linkExits.take).map(f => nextExit = Some(f))

  private def openLink(uri: LinkUri): IO[Unit] =
    Processes.openUri(uri, supervisor)(linkExits.offer).attempt.flatMap {
      case Left(error) => term.warn(Notice.link(error))
      case Right(_) =>
        openers += 1
        listenForExit
    }

  private def linkExit(mask: Int): IO[Unit] = nextExit match {
    case Some(waiter) if (mask & Ready.LinkExit) != 0 =>
      waiter.joinWithNever.flatMap { result =>
        openers -= 1
        nextExit = None
        listenForExit *> (result match {
          case Right(0) => IO.unit
          case Right(status) => term.warn(Notice.linkExit(status))
          case Left(error) => term.warn(Notice.link(error))
        })
      }
    case _ => IO.unit
  }

  private def reportPosition(): Unit = {
    val g = term.grid
    val reports = term.screen.reports
    if (reports.mouseFormat == 1016)
      reports.mouseMove(g.pixelY(pointerY), g.pixelX(pointerX), modifiers)
    else {
      val cell = g.index(pointerX, pointerY)
      reports.mouseMove(cell / g.cols, cell % g.cols, modifiers)
    }
  }

  private def autoScroll(direction: Int): Unit = {
    if (direction != scrollDirection) {
      scrollDirection = direction
      scrollAt = if (direction == 0) Long.MaxValue else Clock.now() + 80000000L
    }
  }

  def cancelPress(): Unit = {
    leftPress = None
    autoScroll(0)
    lastCell = -1
  }

  private def extend(p: LeftPress): Unit = {
    val grid = term.grid
    p.top = term.top
    val row = p.top + grid.row(pointerY)
    val column = grid.column(pointerX)
    val backward = row < p.row || (row == p.row && column < p.column)
    val from = term.screen.page.edge(p.row, p.column, backward)
    val to = term.screen.page.edge(row, column, backward)
    if (from != to) {
      p.startDrag()
      val first = from.min(to)
      val last = from.max(to) - 1
      if (term.anchor != first || term.tip != last)
        term.select(first, last)
    } else if (term.anchor >= 0) term.clearSelection()
  }

  private def tickDrag(now: Long): Unit = leftPress.foreach { p =>
    if (p.generation != term.screen.generation) cancelPress()
    else if (clicks == 1) {
      if (now >= scrollAt) {
        if (term.scroll(scrollDirection)) scrollAt = now + 50000000L
        else autoScroll(0)
      }
      if (p.dragging && p.top != term.top) extend(p)
    }
  }

  private def move(x: Double, y: Double): Unit = {
    pointerX = x
    pointerY = y
    leftPress match {
      case Some(p) if p.generation != term.screen.generation =>
        cancelPress()
      case Some(p) if clicks == 1 =>
        extend(p)
        if ((y - p.y).abs >= 3) p.startDrag()
        if (p.dragging && !term.screen.alternate)
          autoScroll(term.grid.scrollDirection(y))
      case None if reporting && !onNotice && noticeButtons == 0 =>
        reportPosition()
      case _ => ()
    }
  }

  private def pressLeft(time: Int): Unit = {
    val grid = term.grid
    val cell = term.origin + pointerCell
    val link = ctrlLink()
    val known = link.exists(_.uri.isDefined)
    leftPress = Some(
      LeftPress(
        term.screen.generation,
        cell / grid.cols,
        grid.column(pointerX),
        pointerY,
        link,
      )
    )
    clicks =
      if (
        !known && lastCell == cell && (time - lastClick).toLong.abs < options.mouse.doubleClickMs
      )
        clicks % 3 + 1
      else 1
    lastClick = time
    lastCell = if (known) -1 else cell
    val cols = term.grid.cols
    val first = cell / cols * cols
    val last = first + cols - 1
    if (clicks == 3) {
      if ((modifiers & Ctrl) == 0 || !term.selectOutput(cell))
        term.select(first, last)
    } else if (clicks == 2) {
      val (start, end) = term.screen.page.wordAt(cell)
      term.select(start, end)
    } else if (term.anchor >= 0) term.clearSelection()
  }

  private def button(
      serial: Int,
      code: Int,
      down: Boolean,
      time: Int,
  ): IO[Unit] = IO.defer {
    if (term.focused) term.focusSerial = Some(serial)
    val b = code match {
      case 0x110 => 1
      case 0x112 => 2
      case 0x111 => 3
      case _ => 0
    }
    // Swallow the matching release even if the banner disappeared on press.
    if (!down && (noticeButtons & (1 << b)) != 0) IO {
      noticeButtons &= ~(1 << b)
    }
    else if (down && b > 0 && onNotice) IO {
      noticeButtons |= 1 << b
      if (b == 1) {
        cancelPress()
        term.dismissNotice()
      }
    }
    else if (reporting && leftPress.isEmpty && b > 0) IO {
      reportPosition()
      term.screen.reports.mouseButton(b, down, modifiers)
    }
    else if (b == 2 && down && options.mouse.middlePaste) clipboard.paste
    else if (b == 1 && down) IO(pressLeft(time))
    else if (b == 1) leftPress.traverse_ { p =>
      leftPress = None
      autoScroll(0)
      if (p.generation != term.screen.generation) IO.unit
      else if (!p.dragging && clicks == 1 && p.link.nonEmpty)
        p.link.traverse_(releaseLink)
      else if (options.mouse.copyOnSelect && term.anchor >= 0)
        clipboard.copy(serial)
      else IO.unit
    }
    else IO.unit
  }

  private def scroll(value: Double): Unit = {
    if (leftPress.isEmpty && onNotice) return
    wheel += value
    val steps = (wheel / 10).toInt.max(-100).min(100)
    wheel -= steps * 10
    for (_ <- 0 until steps.abs) {
      if (leftPress.nonEmpty && clicks == 1 && !term.screen.alternate) {
        leftPress.foreach { p =>
          p.startDrag()
          if (term.scroll(-options.scrolling.lines * steps.sign)) extend(p)
        }
      } else if (reporting) {
        reportPosition()
        val b = if (steps < 0) 4 else 5
        term.screen.reports.mouseButton(b, true, modifiers)
        term.screen.reports.mouseButton(b, false, modifiers)
      } else if ((modifiers & Ctrl) != 0 && options.mouse.wheelZoom)
        size = (size - steps.sign).max(6).min(64)
      else if (term.screen.alternate) {
        if (term.screen.alternateScroll)
          term.text(term.screen.reports.cursor(if (steps < 0) 'A' else 'B'))
      } else {
        cancelPress()
        term.scroll(-options.scrolling.lines * steps.sign)
      }
    }
  }

  private val mouse = WlPointer.events[IO].collect {
    case (_, WlPointer.Event.Enter(serial, _, x, y)) =>
      IO {
        enterSerial = Some(serial)
        lastShape = None
        move(x.toDouble, y.toDouble)
      }
    case (_, WlPointer.Event.Motion(_, x, y)) =>
      IO(move(x.toDouble, y.toDouble))
    case (_, WlPointer.Event.Leave(_, _)) => IO(leave())
    case (_, WlPointer.Event.Button(serial, time, code, state)) =>
      button(serial, code, state == WlPointer.ButtonState.Pressed, time)
    case (_, WlPointer.Event.Axis(_, WlPointer.Axis.VerticalScroll, value)) =>
      IO(scroll(value.toDouble))
  }

  val events = keys.orElse(mouse).orElse(ime.events).orElse(clipboard.events)
  def position: IO[Unit] = ime.position *> hover
  def deadline: Long = next.min(scrollAt)

  private def devices: IO[Unit] = win.seat.traverse_ { seat =>
    val k =
      if (hasKeyboard == win.keyboard) IO.unit
      else {
        hasKeyboard = win.keyboard
        if (hasKeyboard) keyboard.swap(seat.getKeyboard.managed.map(Some(_)))
        else keyboard.clear *> IO(focus(None))
      }
    val p =
      if (hasPointer == win.pointer) IO.unit
      else {
        hasPointer = win.pointer
        if (hasPointer) pointer.swap(seat.getPointer.managed.flatMap { ptr =>
          win.cursor.traverse(_.getPointer(ptr).managed).map(Some(_))
        })
        else pointer.clear *> IO(leave())
      }
    k *> p
  }

  def tick(mask: Int): IO[Unit] = IO.defer {
    val now = Clock.now()
    tickDrag(now)
    val key =
      if (now < next || repeat < 0) IO.unit
      else {
        next = now + 1000000000L / rate
        press(0, repeat, true)
      }
    devices *> key *> clipboard.tick *> linkExit(mask)
  }
}

object Input {
  private def nativeShape(shape: PointerShape): WpCursorShapeDeviceV1.Shape = {
    import WpCursorShapeDeviceV1.Shape
    shape match {
      case PointerShape.Default => Shape.Default
      case PointerShape.ContextMenu => Shape.ContextMenu
      case PointerShape.Help => Shape.Help
      case PointerShape.Pointer => Shape.Pointer
      case PointerShape.Progress => Shape.Progress
      case PointerShape.Wait => Shape.Wait
      case PointerShape.Cell => Shape.Cell
      case PointerShape.Crosshair => Shape.Crosshair
      case PointerShape.Text => Shape.Text
      case PointerShape.VerticalText => Shape.VerticalText
      case PointerShape.Alias => Shape.Alias
      case PointerShape.Copy => Shape.Copy
      case PointerShape.Move => Shape.Move
      case PointerShape.NoDrop => Shape.NoDrop
      case PointerShape.NotAllowed => Shape.NotAllowed
      case PointerShape.Grab => Shape.Grab
      case PointerShape.Grabbing => Shape.Grabbing
      case PointerShape.EResize => Shape.EResize
      case PointerShape.NResize => Shape.NResize
      case PointerShape.NeResize => Shape.NeResize
      case PointerShape.NwResize => Shape.NwResize
      case PointerShape.SResize => Shape.SResize
      case PointerShape.SeResize => Shape.SeResize
      case PointerShape.SwResize => Shape.SwResize
      case PointerShape.WResize => Shape.WResize
      case PointerShape.EwResize => Shape.EwResize
      case PointerShape.NsResize => Shape.NsResize
      case PointerShape.NeswResize => Shape.NeswResize
      case PointerShape.NwseResize => Shape.NwseResize
      case PointerShape.ColResize => Shape.ColResize
      case PointerShape.RowResize => Shape.RowResize
      case PointerShape.AllScroll => Shape.AllScroll
      case PointerShape.ZoomIn => Shape.ZoomIn
      case PointerShape.ZoomOut => Shape.ZoomOut
    }
  }

  def open(
      win: Window,
      term: Terminal,
      clipboard: Clipboard,
  ) =
    for {
      xkb <- Keyboard.open
      supervisor <- Supervisor[IO]
      linkExits <- Resource.eval(Queue.bounded[IO, Either[Throwable, Int]](8))
      keyboard <- NonEmptyHotswap.empty[IO, W[WlKeyboard]]
      pointer <- NonEmptyHotswap.empty[IO, Option[W[WpCursorShapeDeviceV1]]]
    } yield new Input(
      win,
      term,
      clipboard,
      xkb,
      supervisor,
      linkExits,
      keyboard,
      pointer,
    )
}
