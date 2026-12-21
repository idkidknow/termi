package termi

import cats.effect.{FiberIO, IO, Resource}
import cats.effect.std.NonEmptyHotswap
import scala.concurrent.ExecutionContext
import termi.config.Options
import termi.graphics.*
import termi.vt.View
import wayland4s.cats.client.protocol.*
import wayland4s.egl.cats.EglWindow
import wayland4s.protocols.cats.client.wp.presentation_time.*

/** The event loop owns the grid. EGL and GL stay on IOApp.MainThread. */
final class Display(
    win: Window,
    window: EglWindow[IO],
    preparing: FiberIO[(EglSession, IO[Unit])],
    timings: Timings,
    trace: Boolean,
    graphics: ExecutionContext,
) {
  private var renderer = Option.empty[Gpu]
  private var pending = Option.empty[FiberIO[Gpu]]
  private var submitted = false
  private var gpuSubmitted = false
  private var checkSize = false
  private var content = false
  private var presented = false

  // A superseded commit may never be presented.
  val feedback = WpPresentationFeedback.events[IO].collect {
    case (
          proxy,
          WpPresentationFeedback.Event.Presented(hi, lo, ns, _, _, _, _),
        ) =>
      IO {
        if (!presented) {
          val seconds = (hi.toLong << 32) | (lo.toLong & 0xffffffffL)
          timings.at("presented", seconds * 1000000000L + ns)
          presented = true
        }
      } *> proxy.destroyLocal
    case (proxy, WpPresentationFeedback.Event.Discarded()) => proxy.destroyLocal
  }

  private def observe(term: Terminal): IO[Unit] =
    if (!trace || presented || term.firstOutput || !win.monotonicPresentation)
      IO.unit
    else win.presentation.fold(IO.unit)(_.feedback(win.surface).acquire.void)

  def invalidate(): Unit = renderer.foreach(_.invalidate())

  def busy: Boolean = pending.isDefined

  def resize(g: Grid): IO[Unit] = {
    val resize = window.resize(g.width, g.height)
    (if (renderer.isEmpty) resize else resize.evalOn(graphics)) *>
      win.configure *> IO { checkSize = true }
  }

  private def schedule(action: IO[Gpu]): IO[Unit] = IO.uncancelable { _ =>
    action.evalOn(graphics).start.flatMap(f => IO { pending = Some(f) })
  }

  def await(events: IO[Int], canActivate: Boolean): IO[Int] = {
    def either(ready: IO[Unit]) = IO.race(ready, events).map {
      case Left(_) => Ready.Graphics
      case Right(mask) => mask
    }
    pending match {
      case Some(f) => either(f.joinWithNever.void)
      case None if renderer.isEmpty && canActivate =>
        either(preparing.joinWithNever.void)
      case None => events
    }
  }

  def advance(term: Terminal): IO[Unit] = IO.defer {
    pending match {
      case Some(f) =>
        f.joinWithNever.flatMap { gpu =>
          val swapped = renderer.isDefined
          renderer = Some(gpu)
          pending = None
          // EGL may swap a pre-resize buffer. Redraw once if its size is known to be stale.
          if (swapped && checkSize) {
            checkSize = false
            window.attachedSize.map { case (w, h) =>
              if (
                w > 0 && h > 0 && (w != term.grid.width || h != term.grid.height)
              ) {
                timings.mark("size-retry")
                term.dirty = true
              }
            }
          } else IO.unit
        }
      case None =>
        preparing.joinWithNever.flatMap { (session, _) =>
          // Stop wl_shm commits before EGL can enable explicit synchronization.
          win.resized = true
          schedule(window.unsafeAddress.flatMap { w =>
            IO {
              val gpu = session.activate(w)
              timings.mark("egl")
              if (trace) System.err.println("termi renderer " + gpu.name)
              gpu
            }
          })
        }
    }
  }

  def drain: IO[Unit] = IO.defer(pending.fold(IO.unit)(_.joinWithNever.void))

  private def startup(
      g: Grid,
      transparent: Boolean,
      paint: Canvas => IO[Unit],
  ): IO[Unit] = {
    val len = g.width * g.height * 4
    val buffer = for {
      fd <- Descriptors.frame(len)
      _ <- Resource.eval(Pixels.startup(fd, g).use(paint))
      pool <- win.shm.createPool(fd, len).managed
      buf <- pool
        .createBuffer(
          0,
          g.width,
          g.height,
          g.width * 4,
          if (transparent) WlShm.Format.Argb8888 else WlShm.Format.Xrgb8888,
        )
        .managed
    } yield buf

    buffer.use { buf =>
      win.surface.attach(Some(buf), 0, 0) *> win.surface.damage(
        0,
        0,
        win.width,
        win.height,
      ) *>
        win.surface.commit
    }
  }

  def draw(
      term: Terminal,
      fonts: NonEmptyHotswap[IO, Fonts],
      view: View,
      moving: Option[CursorRect],
  ): IO[Unit] = {
    val g = term.grid
    def paint(canvas: Canvas): IO[Unit] = fonts.get.use { font =>
      IO(new Painter(term, font, canvas, view, moving).draw())
    }
    val hasOutput = !term.firstOutput
    def submittedFrame(gpu: Boolean): Unit = {
      if (!submitted) {
        submitted = true
        timings.mark("first-commit")
      }
      if (hasOutput && !content) {
        content = true; timings.mark("content-commit")
      }
      if (gpu && !gpuSubmitted) {
        gpuSubmitted = true; timings.mark("first-swap")
      }
    }
    val submit = renderer match {
      case None =>
        startup(g, term.options.window.opacity < 1, paint) *> IO(
          submittedFrame(false)
        )
      case Some(gpu) =>
        // Finish reading the grid before the asynchronous swap releases the loop.
        val swap = IO {
          gpu.swap()
          submittedFrame(true)
          gpu
        }
        paint(gpu).evalOn(graphics) *> schedule(swap)
    }
    observe(term) *> submit *> IO { term.dirty = false }
  }
}

object Display {
  def open(
      win: Window,
      grid: Grid,
      timings: Timings,
      options: Options,
      graphics: ExecutionContext,
  ): Resource[IO, Display] =
    for {
      window <- EglWindow.create(win.surface, grid.width, grid.height)
      address <- Resource.eval(win.c.display.unsafeAddress)
      start = EglSession.open(address).allocated.evalOn(graphics)
      // Join before releasing wl_display even on cancellation or early exit.
      preparing <- Resource.make(start.start)(_.joinWithNever.attempt.flatMap {
        case Right((_, release)) => release.evalOn(graphics)
        case Left(_) => IO.unit
      })
      display <- Resource.make(
        IO(
          new Display(
            win,
            window,
            preparing,
            timings,
            options.timings,
            graphics,
          )
        )
      )(_.drain)
    } yield display
}
