package termi.tests

import cats.effect.{IO, IOApp, Resource}
import fs2.Stream
import termi.{Descriptors, Globals, W}
import termi.testprotocol.ime.cats.*
import termi.testprotocol.keyboard.cats.*
import wayland4s.cats.client.ClientConnection
import wayland4s.cats.client.protocol.*
import wayland4s.protocols.cats.client.wlr.virtual_pointer.v1.*

/** One connection keeps modifier changes ordered with pointer events. */
private final class Seat(
    connection: ClientConnection[IO],
    pointer: W[ZwlrVirtualPointerV1],
    keyboard: IO[W[ZwpVirtualKeyboardV1]],
    method: W[ZwpInputMethodV2],
) {
  private var active = false
  private var serial = 0
  private val events = method.events.handle {
    case ZwpInputMethodV2.Event.Activate() => IO { active = true }
    case ZwpInputMethodV2.Event.Deactivate() |
        ZwpInputMethodV2.Event.Unavailable() =>
      IO { active = false }
    case ZwpInputMethodV2.Event.Done() => IO { serial += 1 }
    case _ => IO.unit
  }

  private def sync: IO[Unit] = connection.defaultQueue.roundtrip(events)

  private def frame(event: IO[Unit]): IO[Unit] =
    event *> pointer.frame *> sync *> IO.println("ok")

  private def command(line: String): IO[Unit] = line.split(" ").toList match {
    case "mods" :: _ :: mask :: Nil =>
      keyboard.flatMap(_.modifiers(mask.toInt, 0, 0, 0)) *> sync *> IO.println(
        "ok"
      )
    case "m" :: time :: x :: y :: w :: h :: Nil =>
      frame(
        pointer.motionAbsolute(
          time.toLong.toInt,
          x.toInt,
          y.toInt,
          w.toInt,
          h.toInt,
        )
      )
    case "b" :: time :: state :: Nil =>
      val button =
        if (state == "1") WlPointer.ButtonState.Pressed
        else WlPointer.ButtonState.Released
      frame(pointer.button(time.toLong.toInt, 0x110, button))
    case "w" :: time :: steps :: Nil =>
      frame(
        pointer.axis(
          time.toLong.toInt,
          WlPointer.Axis.VerticalScroll,
          wayland4s.core.Fixed.fromBits(steps.toInt * 10 * 256),
        )
      )
    case op :: Nil if op == "p" || op == "c" =>
      sync *> IO.defer {
        if (!active) IO.println("inactive")
        else {
          val edit =
            if (op == "p") method.setPreeditString("zhong", 5, 5)
            else
              method.setPreeditString("", 0, 0) *> method.commitString("中文输入")
          edit *> method.commit(serial) *> sync *> IO.println("active")
        }
      }
    case _ =>
      IO.raiseError(new IllegalArgumentException("invalid seat command"))
  }

  def run: IO[Unit] = {
    val commands = Stream
      .repeatEval(IO.blocking(Option(scala.io.StdIn.readLine())))
      .unNoneTerminate
      .evalMap(command)
    sync *> IO.println("ready") *> commands.compile.drain
  }
}

object InputProbe extends IOApp.Simple {
  override protected def computeWorkerThreadCount = 2

  private def keymap(keyboard: W[ZwpVirtualKeyboardV1]): IO[Unit] = {
    val layout = """xkb_keymap {
      |  xkb_keycodes { minimum = 8; maximum = 255; };
      |  xkb_types {};
      |  xkb_compatibility {};
      |  xkb_symbols {};
      |};""".stripMargin
    val bytes =
      (layout + "\u0000").getBytes(java.nio.charset.StandardCharsets.US_ASCII)
    Descriptors.frame(bytes.length).use { fd =>
      IO {
        require(Descriptors.write(fd, bytes, 0, bytes.length) == bytes.length)
      } *> keyboard.keymap(1, fd, bytes.length)
    }
  }

  private def seat = for {
    connection <- ClientConnection.connect[IO]()
    registry <- connection.display.getRegistry.managed
    globals = new Globals(registry)
    _ <- Resource.eval(connection.defaultQueue.roundtrip(globals.handler))
    seat <- globals.bind(WlSeat, 5).managed
    manager <- globals.bind(ZwlrVirtualPointerManagerV1).managed
    keys <- globals.bind(ZwpVirtualKeyboardManagerV1).managed
    ime <- globals.bind(ZwpInputMethodManagerV2).managed
    pointer <- manager.createVirtualPointer(None).managed
    // The early focus and hotplug cases must start without a keyboard.
    keyboard <- keys
      .createVirtualKeyboard(seat)
      .managed
      .evalTap(keymap)
      .memoizedAcquire
    _ <- Resource.eval(connection.defaultQueue.roundtrip(globals.handler))
    method <- ime.getInputMethod(seat).managed
  } yield new Seat(connection, pointer, keyboard, method)

  def run: IO[Unit] = {
    require(
      sys.env.get("WLR_BACKENDS").contains("headless"),
      "requires an isolated headless Sway session",
    )
    seat.use(_.run)
  }
}
