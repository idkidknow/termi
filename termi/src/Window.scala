package termi

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import termi.config.{Options, WindowMode, WindowOptions}
import termi.graphics.Fonts
import wayland4s.cats.client.*
import wayland4s.cats.client.protocol.*
import wayland4s.protocols.cats.client.wp.cursor_shape.v1.*
import wayland4s.protocols.cats.client.wp.fractional_scale.v1.*
import wayland4s.protocols.cats.client.wp.presentation_time.*
import wayland4s.protocols.cats.client.wp.text_input.v3.*
import wayland4s.protocols.cats.client.wp.viewporter.*
import wayland4s.protocols.cats.client.xdg.decoration.v1.*
import wayland4s.protocols.cats.client.xdg.shell.*

type W[I] = Proxy[IO, I]

final class Globals(registry: W[WlRegistry]) {
  private var all = List.empty[WlRegistry.Event.Global]

  val handler = registry.events.handle {
    case g: WlRegistry.Event.Global => IO { all = g :: all }
    case WlRegistry.Event.GlobalRemove(id) =>
      IO { all = all.filterNot(_.name == id) }
  }

  def optional[I](
      api: Interface[I],
      maxVersion: Int = 1,
  ): Option[Creation[IO, I]] =
    all.find(_.interface == api.name).map { g =>
      registry.bind(g.name, api, g.version.min(maxVersion))
    }

  def bind[I](api: Interface[I], maxVersion: Int = 1): Creation[IO, I] =
    optional(api, maxVersion).getOrElse(
      sys.error(s"compositor does not advertise ${api.name}")
    )
}

final class Window(
    val c: ClientConnection[IO],
    compositor: W[WlCompositor],
    val surface: W[WlSurface],
    val shm: W[WlShm],
    val top: W[XdgToplevel],
    val seat: Option[W[WlSeat]],
    val cursor: Option[W[WpCursorShapeManagerV1]],
    val textInput: Option[W[ZwpTextInputV3]],
    val dataManager: Option[W[WlDataDeviceManager]],
    val viewport: Option[W[WpViewport]],
    val presentation: Option[W[WpPresentation]],
    fraction: Option[W[WpFractionalScaleV1]],
    wm: W[XdgWmBase],
    xdg: W[XdgSurface],
) {
  private var pendingWidth = 0
  private var pendingHeight = 0
  private var configured = false
  var width = 0
  var height = 0
  var scale = 120
  var closed = false
  var resized = true
  var keyboard = false
  var pointer = false
  var fullscreen = false
  var monotonicPresentation = false

  private val shell = Events.all[IO].collect {
    case wm.events(XdgWmBase.Event.Ping(serial)) => wm.pong(serial)
    case top.events(XdgToplevel.Event.Close()) => IO { closed = true }
    case top.events(XdgToplevel.Event.Configure(w, h, _)) =>
      IO {
        pendingWidth = w
        pendingHeight = h
      }
    case xdg.events(XdgSurface.Event.Configure(serial)) =>
      xdg.ackConfigure(serial) *> IO {
        if (pendingWidth > 0 && pendingWidth != width) {
          width = pendingWidth
          resized = true
        }
        if (pendingHeight > 0 && pendingHeight != height) {
          height = pendingHeight
          resized = true
        }
        configured = true
      }
    case surface.events(WlSurface.Event.PreferredBufferScale(factor))
        if fraction.isEmpty =>
      IO {
        scale = factor.max(1).min(8) * 120
        resized = true
      }
  }

  private val scales = WpFractionalScaleV1.events[IO].collect {
    case (_, WpFractionalScaleV1.Event.PreferredScale(factor)) =>
      IO {
        scale = factor.max(60).min(960)
        resized = true
      }
  }

  private val clocks = WpPresentation.events[IO].collect {
    case (_, WpPresentation.Event.ClockId(clock)) =>
      IO { monotonicPresentation = clock == 1 }
  }

  private val capabilities =
    WlSeat.events[IO].collect { case (_, WlSeat.Event.Capabilities(caps)) =>
      IO {
        keyboard = caps.contains(WlSeat.Capability.Keyboard)
        pointer = caps.contains(WlSeat.Capability.Pointer)
      }
    }

  val events = shell.orElse(scales).orElse(capabilities).orElse(clocks)

  // An alpha-capable surface still benefits from an explicit opaque region.
  def opaque(enabled: Boolean): IO[Unit] =
    if (!enabled) surface.setOpaqueRegion(None)
    else
      compositor.createRegion.managed.use { region =>
        region.add(0, 0, Int.MaxValue, Int.MaxValue) *> surface.setOpaqueRegion(
          Some(region)
        )
      }

  def initialize(options: WindowOptions): IO[Unit] = {
    val mode = options.mode match {
      case WindowMode.Windowed => IO.unit
      case WindowMode.Maximized => top.setMaximized
      case WindowMode.Fullscreen =>
        IO { fullscreen = true } *> top.setFullscreen(None)
    }
    top.setAppId(options.appId) *> top.setTitle(options.title) *> top
      .setMinSize(40, 24) *> mode *> opaque(options.opacity == 1) *>
      surface.commit *> c.defaultQueue
        .dispatch(events)
        .untilM_(IO(configured || closed))
  }

  def pixels(value: Int): Int = Window.pixels(value, scale)
  def logical(value: Int): Int = (value * 120 + scale - 1) / scale

  def grid(font: Fonts, options: Options): Grid = {
    val cw = font.width
    val ch = font.height
    val padX = pixels(options.window.paddingX)
    val padY = pixels(options.window.paddingY)
    if (width <= 0) width = logical(options.window.columns * cw + 2 * padX)
    if (height <= 0) height = logical(options.window.rows * ch + 2 * padY)
    Grid(
      pixels(width).min(16384),
      pixels(height).min(16384),
      cw,
      ch,
      padX,
      padY,
      scale,
    )
  }

  def configure: IO[Unit] = viewport match {
    case Some(v) => v.setDestination(width, height)
    case None =>
      surface.version.flatMap {
        case v if v >= 3 => surface.setBufferScale(scale / 120)
        case _ => IO.unit
      }
  }
}

object Window {
  def pixels(value: Int, scale: Int): Int =
    if (value == 0) 0 else ((value.toLong * scale + 60) / 120).toInt.max(1)

  def open(options: Options): Resource[IO, Window] = for {
    c <- ClientConnection.connect[IO]()
    registry <- c.display.getRegistry.managed
    g = new Globals(registry)
    _ <- Resource.eval(c.defaultQueue.roundtrip(g.handler))
    comp <- g.bind(WlCompositor, 6).managed
    shm <- g.bind(WlShm).managed
    wm <- g.bind(XdgWmBase).managed
    seat <- g.optional(WlSeat, 7).traverse(_.managed)
    data <- g.optional(WlDataDeviceManager, 3).traverse(_.managed)
    cursor <- g.optional(WpCursorShapeManagerV1).traverse(_.managed)
    input <- g
      .optional(ZwpTextInputManagerV3)
      .filter(_ => options.keyboard.ime)
      .traverse(_.managed)
    presentation <- Option
      .when(options.timings)(g.optional(WpPresentation))
      .flatten
      .traverse(_.managed)
    surface <- comp.createSurface.managed
    xdg <- wm.getXdgSurface(surface).managed
    top <- xdg.getToplevel.managed
    _ <- g.optional(ZxdgDecorationManagerV1).traverse_ { creation =>
      for {
        manager <- creation.managed
        decoration <- manager.getToplevelDecoration(top).managed
        _ <- Resource.eval(
          decoration.setMode(ZxdgToplevelDecorationV1.Mode.ClientSide)
        )
      } yield ()
    }
    text <- (input, seat).tupled.traverse((m, s) => m.getTextInput(s).managed)
    scaling <- (
      g.optional(WpViewporter),
      g.optional(WpFractionalScaleManagerV1),
    ).tupled.traverse { (vp, fs) =>
      for {
        v <- vp.managed
        m <- fs.managed
        dest <- v.getViewport(surface).managed
        fraction <- m.getFractionalScale(surface).managed
      } yield (dest, fraction)
    }
    win = new Window(
      c,
      comp,
      surface,
      shm,
      top,
      seat,
      cursor,
      text,
      data,
      scaling.map(_._1),
      presentation,
      scaling.map(_._2),
      wm,
      xdg,
    )
    _ <- Resource.eval(win.initialize(options.window))
  } yield win
}
