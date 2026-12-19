package termi.input

import cats.effect.{IO, Resource}
import cats.effect.std.NonEmptyHotswap
import cats.syntax.all.*
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.posix.unistd.close
import termi.{Descriptors, Poller, Terminal, W, Window}
import wayland4s.cats.client.*
import wayland4s.cats.client.protocol.*

/** Self-paste needs the same loop to service both ends of the pipe. */
final class Clipboard(
    device: Option[(W[WlDataDeviceManager], W[WlDataDevice])],
    source: NonEmptyHotswap[IO, Option[W[WlDataSource]]],
    reader: NonEmptyHotswap[IO, Option[Int]],
    poller: Poller,
    term: Terminal,
) {
  private val formats =
    List("text/plain;charset=utf-8", "UTF8_STRING", "text/plain")
  private var offers = Map.empty[W[WlDataOffer], Set[String]]
  private var selection = Option.empty[W[WlDataOffer]]
  private var own = Option.empty[W[WlDataSource]]
  private var data = Array.emptyByteArray
  private var incoming = -1
  private val bytes = new ByteArrayOutputStream()
  private val buf = new Array[Byte](16384)

  private final class Send(
      val fd: Int,
      val release: IO[Unit],
      val text: Array[Byte],
  ) {
    var offset = 0
    def done(): Boolean = {
      val n = Descriptors.write(fd, text, offset, text.length - offset)
      if (n > 0) offset += n
      n < 0 || offset == text.length
    }
  }
  private var sending = List.empty[Send]

  def copy(serial: Int): IO[Unit] = copy(serial, term.selection)

  def copy(serial: Int, text: => String): IO[Unit] = IO.defer {
    publish(serial, text.getBytes(UTF_8))
  }

  private def publish(serial: Int, text: Array[Byte]): IO[Unit] =
    device match {
      case Some((manager, d)) if text.nonEmpty =>
        source.swap(manager.createDataSource.managed.map(Some(_))) *>
          source.get.use(_.traverse_ { s =>
            IO {
              own = Some(s)
              data = text
            } *>
              formats.traverse_(s.offer) *> d.setSelection(Some(s), serial)
          })
      case _ => IO.unit
    }

  private def pipe(
      offer: W[WlDataOffer],
      mime: String,
  ): Resource[IO, Option[Int]] = {
    val ends = IO(Descriptors.pipe())
    // Mask cancellation until Wayland owns the write end.
    Resource
      .make(ends.flatMap { (read, write) =>
        val request =
          offer.receive(mime, write).guarantee(IO(close(write)).void)
        (request *> IO {
          poller.clipboard(read, false)
          read
        })
          .onError(_ => IO(close(read)).void)
      })(n => IO(close(n)).void)
      .map(Some(_))
  }

  def paste: IO[Unit] = IO.defer {
    val target = selection.flatMap { offer =>
      val types = offers.getOrElse(offer, Set.empty)
      formats.find(types).map(mime => pipe(offer, mime))
    }
    target.traverse_ { p =>
      reader.swap(p) *> reader.get.use { fd =>
        IO {
          incoming = fd.getOrElse(-1)
          bytes.reset()
        }
      }
    }
  }

  private def receive(): Boolean = {
    var remaining = 262144
    while (remaining > 0) {
      val n = try Descriptors.read(incoming, buf)
      catch { case _: java.io.IOException => -2 }
      if (n == 0) return false
      if (n == -1)
        term.text(
          Clipboard.clean(new String(bytes.toByteArray, UTF_8)),
          paste = true,
        )
      if (n < 0 || bytes.size() + n > 8 * 1024 * 1024) {
        incoming = -1
        bytes.reset()
        return true
      }
      bytes.write(buf, 0, n)
      remaining -= n
    }
    false
  }

  def tick: IO[Unit] = IO.uncancelable { _ =>
    val (done, active) = sending.partition(_.done())
    sending = active
    // Drain even when unfocused, so a background write never fires on focus.
    val copy = term.screen.takeClipboardWrite().traverse_ { text =>
      term.focusSerial.traverse_(serial => publish(serial, text))
    }
    done.traverse_(_.release) *> copy *> IO.defer {
      if (incoming >= 0 && receive()) reader.clear else IO.unit
    }
  }

  private def discard(offer: W[WlDataOffer]): IO[Unit] = IO.defer {
    if (offers.contains(offer)) {
      offers -= offer
      offer.destroy
    } else IO.unit
  }

  val events = WlDataDevice
    .events[IO]
    .collectMasked {
      case (_, WlDataDevice.Event.DataOffer(offer)) =>
        _ => IO { offers += offer -> Set.empty }
      case (_, WlDataDevice.Event.Enter(_, _, _, _, ObjectRef.Known(offer))) =>
        _ => discard(offer)
      case (_, WlDataDevice.Event.Selection(id)) =>
        _ =>
          val previous = selection
          selection = id match {
            case ObjectRef.Known(offer) => Some(offer)
            case _ => None
          }
          previous.filterNot(selection.contains).traverse_(discard)
    }
    .orElse(WlDataOffer.events[IO].collect {
      case (offer, WlDataOffer.Event.Offer(mime)) =>
        IO { offers = offers.updatedWith(offer)(_.map(_ + mime)) }
    })
    .orElse(WlDataSource.events[IO].collectMasked {
      case (s, WlDataSource.Event.Cancelled()) if own.contains(s) =>
        _ =>
          own = None
          data = Array.emptyByteArray
          source.clear
      case (s, WlDataSource.Event.Send(_, fd))
          if own.contains(s) && data.nonEmpty =>
        _ =>
          fd.take.allocated.flatMap { (n, release) =>
            IO {
              poller.clipboard(n, true)
              sending = new Send(n, release, data) :: sending
            }.handleErrorWith(_ => release)
          }
    })

  def shutdown: IO[Unit] = IO.defer {
    sending.traverse_(_.release) *> offers.keys.toList.traverse_(discard)
  }
}

object Clipboard {
  def clean(s: String): String =
    s.replace("\r\n", "\n")
      .replace('\n', '\r')
      .filter(c =>
        c == '\r' || c == '\t' || (c >= ' ' && (c < 127 || c >= 160))
      )

  def open(
      win: Window,
      poller: Poller,
      term: Terminal,
  ): Resource[IO, Clipboard] =
    for {
      device <- (win.dataManager, win.seat).tupled.traverse { (m, s) =>
        m.getDataDevice(s).managed.map(d => (m, d))
      }
      source <- NonEmptyHotswap.empty[IO, W[WlDataSource]]
      reader <- NonEmptyHotswap.empty[IO, Int]
      clipboard <- Resource.make(
        IO(new Clipboard(device, source, reader, poller, term))
      )(_.shutdown)
    } yield clipboard
}
