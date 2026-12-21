package termi

import cats.effect.{IO, Resource}
import cats.effect.std.NonEmptyHotswap
import cats.syntax.all.*
import fs2.Stream
import scala.concurrent.ExecutionContext
import termi.config.{ConfigWatch, FontOptions, Options}
import termi.graphics.{CursorMotion, Fonts}
import termi.input.{Clipboard, Input}
import wayland4s.cats.client.ClientConnection.TryFlushResult
import wayland4s.cats.client.protocol.*
import wayland4s.protocols.cats.client.xdg.shell.*

final class Loop(
    win: Window,
    term: Terminal,
    watch: Option[ConfigWatch],
    timings: Timings,
    display: Display,
    fonts: NonEmptyHotswap[IO, Fonts],
    frames: NonEmptyHotswap[IO, Option[W[WlCallback]]],
    poller: Poller,
    input: Input,
) {
  private val c = win.c
  private def options = term.options
  private var fontPx = win.pixels(options.font.size)
  private var waiting = false
  private var blocked = false
  private var initial = true
  private var firstFeedback = true
  private val motion = new CursorMotion

  private val frameEvents =
    WlCallback.events[IO].collect { case (_, WlCallback.Event.Done(_)) =>
      IO {
        waiting = false
        if (firstFeedback) {
          firstFeedback = false
          timings.mark("frame-callback")
        }
      } *> frames.clear
    }

  private val handler =
    win.events.orElse(frameEvents).orElse(input.events).orElse(display.feedback)

  private def flush(): Unit = blocked = !term.eof && !term.flush()

  private def changeFont(font: FontOptions, pixels: Int): IO[Unit] =
    fonts.swap(Fonts.open(font, pixels, win.scale)) *> IO {
      display.invalidate()
      fontPx = pixels
    }

  private def configure(loaded: Options): IO[Unit] = {
    val old = options
    val next = old.updated(loaded)
    if (next == old) return IO(term.clearNotice(Notice.Source.Config))
    val fontChanged = old.font != next.font
    val size =
      if (next.font.size != old.font.size) next.font.size else input.size
    val prepare =
      if (fontChanged) changeFont(next.font, win.pixels(size)) else IO.unit
    prepare.attempt.flatMap {
      case Left(error) => term.warn(Notice.reload(error))
      case Right(_) =>
        val before = old.window
        val after = next.window
        IO {
          input.configure(next)
          term.configure(next)
          if (next.cursor.animationMs == 0) motion.reset()
          term.clearNotice(Notice.Source.Config)
          if (
            fontChanged || before.paddingX != after.paddingX || before.paddingY != after.paddingY
          )
            win.resized = true
          if (!blocked) flush()
        } *> (if (
                before.title != after.title || (before.dynamicTitle && !after.dynamicTitle)
              )
                win.top.setTitle(after.title)
              else IO.unit) *>
          (if ((before.opacity == 1) != (after.opacity == 1))
             win.opaque(after.opacity == 1)
           else IO.unit)
    }
  }

  private def reload(mask: Int): IO[Unit] = watch match {
    case Some(w)
        if (mask & (Ready.Config | Ready.Reloaded)) != 0 || w.deadline != Long.MaxValue =>
      IO.defer(w.tick(mask))
        .flatMap(_.traverse_ { result =>
          val watch = result.watches.fold(
            e => term.warn(Notice.watch(e)),
            _ => IO(term.clearNotice(Notice.Source.Watch)),
          )
          watch *> result.options.fold(
            e => term.warn(Notice.reload(e)),
            _.traverse_(configure),
          )
        })
    case _ => IO.unit
  }

  private def resize: IO[Unit] = IO.defer {
    val next = win.pixels(input.size)
    val reload =
      if (next == fontPx && term.grid.scale == win.scale) IO.unit
      else changeFont(options.font, next)
    if (display.busy || (!win.resized && next == fontPx)) IO.unit
    else
      reload *> fonts.get
        .use { font =>
          IO {
            val g = win.grid(font, options)
            win.resized = false
            if (term.grid != g) {
              input.cancelPress()
              term.grid = g
              term.revision += 1
              term.clearSelection()
              term.screen.resize(g.cols, g.rows, g.cw, g.ch)
              term.child.resize(g)
              // A 2048 notification must not wait for the next input event.
              if (!blocked) flush()
            }
            term.dirty = true
            g
          }
        }
        .flatMap(display.resize)
  }

  private def draw: IO[Unit] = IO.defer {
    if (
      (!term.dirty && !motion.active) || waiting || display.busy || win.closed || (initial && term.firstOutput && Clock
        .now() < term.firstDeadline)
    ) IO.unit
    else {
      val view = term.display
      val moving =
        if (options.cursor.animationMs == 0) None
        else
          motion.step(
            view,
            term.grid,
            options.cursor.animationMs,
            Clock.now(),
            term.cursorOn,
          )
      frames.swap(win.surface.frame.managed.map(Some(_))) *>
        IO {
          waiting = true
          initial = false
        } *> display.draw(term, fonts, view, moving)
    }
  }

  private def waitForEvents: IO[Int] = c.defaultQueue.prepareRead.use {
    case None => IO.pure(0)
    case Some(reservation) =>
      c.tryFlush.flatMap {
        case TryFlushResult.Err(e) => IO.raiseError(e)
        case result =>
          poller.writable(result == TryFlushResult.WouldBlock, blocked)
          val flash =
            if (term.flashUntil == 0) Long.MaxValue else term.flashUntil
          val deadline = input.deadline
            .min(watch.fold(Long.MaxValue)(_.deadline))
            .min(flash)
            .min(term.cursorDeadline)
            .min(term.screen.syncDeadline)
            .min(
              if (initial && !display.busy) term.firstDeadline
              else Long.MaxValue
            )
          // Process the configure triggered by the first map before EGL takes a buffer.
          val canActivate = !waiting || !firstFeedback
          val poll = input.await(poller.waitFor(deadline))
          val events = watch match {
            case Some(w)
                if !display.busy && term.screen.syncDeadline == Long.MaxValue =>
              w.await(poll)
            case _ => poll
          }
          display.await(events, canActivate).flatTap { mask =>
            if ((mask & Ready.Wayland) != 0) reservation.read else IO.unit
          }
      }
  }

  private def process(mask: Int): IO[Unit] =
    c.defaultQueue.dispatchPending(handler) *> IO {
      if (
        term.screen.syncDeadline != Long.MaxValue && term.screen.expireSync(
          Clock.now()
        )
      )
        term.dirty = true
      if (!term.eof && (mask & (Ready.Pty | Ready.ChildExit)) != 0) {
        term.read(timings)
        if (term.eof) poller.detachPty()
      }
      if (term.flashUntil != 0 && Clock.now() >= term.flashUntil) {
        term.flashUntil = 0
        term.dirty = true
      }
      term.tickCursor()
      term.screen
        .takeTitle()
        .filter(_ => options.window.dynamicTitle)
    }.flatMap(
      _.traverse_(s =>
        win.top.setTitle(if (s.isEmpty) options.window.title else s)
      )
    ) *>
      input.tick(mask) *> IO {
        flush()
      } *> (if ((mask & Ready.Graphics) != 0) display.advance(term)
            else IO.unit) *>
      reload(mask) *> resize *> input.position *> draw

  private def step(mask: Int): IO[Option[Int]] =
    process(mask) *> IO {
      val status =
        if ((mask & Ready.ChildExit) != 0 || term.eof) term.child.status()
        else None
      status.orElse(Option.when(win.closed)(0))
    }

  def run: IO[Int] = {
    val events = Stream.emit(Ready.Pty) ++ Stream.repeatEval(waitForEvents)
    events.evalMapFilter(step).head.compile.lastOrError
  }
}

object Loop {
  def open(
      win: Window,
      options: Options,
      timings: Timings,
      graphics: ExecutionContext,
      watch: Option[ConfigWatch],
      notices: List[Notice],
  ): Resource[IO, Loop] = {
    for {
      fonts <- NonEmptyHotswap(
        Fonts.open(options.font, win.pixels(options.font.size), win.scale)
      )
      grid <- Resource.eval(fonts.get.use(font => IO(win.grid(font, options))))
      _ <- Resource.eval(IO(timings.mark("font")))
      term <- Terminal.open(
        grid,
        options,
        timings,
        win.dataManager.isDefined && win.seat.isDefined,
        win.cursor.isDefined && win.seat.isDefined,
        notices,
      )
      frames <- NonEmptyHotswap.empty[IO, W[WlCallback]]
      fd <- Resource.eval(win.c.fd)
      p <- Poller.open(fd, term.child, watch)
      clipboard <- Clipboard.open(win, p, term)
      input <- Input.open(win, term, clipboard)
      display <- Display.open(
        win,
        term.grid,
        timings,
        options,
        graphics,
      )
    } yield new Loop(
      win,
      term,
      watch,
      timings,
      display,
      fonts,
      frames,
      p,
      input,
    )
  }
}
