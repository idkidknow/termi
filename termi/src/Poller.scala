package termi

import cats.effect.{
  FileDescriptorPollHandle,
  FileDescriptorPoller,
  IO,
  Resource,
}
import scala.concurrent.duration.*
import scala.scalanative.linux.epoll.*
import scala.scalanative.posix.errno.*
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.config.ConfigWatch

/** Each descriptor uses adjacent bits for read and write readiness. */
object Ready {
  val Wayland = 1
  val Pty = 4
  val ChildExit = 16
  val Clipboard = 32
  val Graphics = 128
  val Config = 256
  val Reloaded = 512
  val LinkExit = 1024
}

final class Poller private (
    ep: Int,
    display: Int,
    master: Int,
    watchesChild: Boolean,
    handle: FileDescriptorPollHandle,
) {
  private var wantDisplay = false
  private var wantPty = false
  private var detached = false
  // The epoll_event stride depends on the target architecture.
  private val capacity = 8
  private val events =
    new Array[Byte](scalanative_epoll_event_size().toInt * capacity)

  private def watch(
      fd: Int,
      bit: Int,
      write: Boolean = false,
      modify: Boolean = false,
  ): Unit = {
    val event = stackalloc[Byte](scalanative_epoll_event_size())
    val flags = if (write) EPOLLIN | EPOLLOUT else EPOLLIN
    scalanative_epoll_event_set(event, 0, flags.toUInt, bit.toULong)
    val op = if (modify) EPOLL_CTL_MOD else EPOLL_CTL_ADD
    if (epoll_ctl(ep, op, fd, event) < 0) throw Descriptors.failure("epoll_ctl")
  }

  def detachPty(): Unit = {
    if (!detached) {
      if (epoll_ctl(ep, EPOLL_CTL_DEL, master, null) < 0)
        throw Descriptors.failure("epoll remove PTY")
      detached = true
    }
  }

  def writable(wayland: Boolean, pty: Boolean): Unit = {
    if (wantDisplay != wayland) {
      watch(display, Ready.Wayland, wayland, modify = true)
      wantDisplay = wayland
    }
    if (!detached && wantPty != pty) {
      watch(master, Ready.Pty, pty, modify = true)
      wantPty = pty
    }
  }

  def clipboard(fd: Int, write: Boolean): Unit = {
    Descriptors.nonblocking(fd)
    watch(fd, Ready.Clipboard, write)
  }

  private def ready(): Int = {
    val count = epoll_wait(ep, events.at(0), capacity, 0)
    if (count < 0 && errno != EINTR) throw Descriptors.failure("epoll_wait")
    val flags = stackalloc[UInt]()
    val data = stackalloc[ULong]()
    var result = 0
    var i = 0
    while (i < count) {
      scalanative_epoll_event_get(events.at(0), i, flags, data)
      val mask = (!flags).toInt
      val source = (!data).toInt
      if ((mask & (EPOLLIN | EPOLLHUP | EPOLLERR)) != 0) result |= source
      if ((mask & EPOLLOUT) != 0) result |= source << 1
      i += 1
    }
    result
  }

  private val read = handle.pollReadRec[Unit, Int](()) { _ =>
    IO {
      val mask = ready()
      if (mask == 0) Left(()) else Right(mask)
    }
  }

  def waitFor(until: Long): IO[Int] = {
    val deadline =
      if (detached && !watchesChild) until.min(Clock.now() + 50000000L)
      else until
    if (deadline == Long.MaxValue) read
    else {
      val remaining = deadline - Clock.now()
      if (remaining <= 0) IO.pure(0)
      else read.timeoutTo(remaining.nanos, IO.pure(0))
    }
  }
}

object Poller {
  def open(
      display: Int,
      child: Child,
      config: Option[ConfigWatch],
  ): Resource[IO, Poller] = for {
    poller <- Resource.eval(FileDescriptorPoller.get)
    ep <- Descriptors.own("epoll_create1")(epoll_create1(EPOLL_CLOEXEC))
    pidfd <- Processes.descriptor(child.pid)
    handle <- poller.registerFileDescriptor(ep, true, false)
    loop = new Poller(ep, display, child.fd, pidfd.isDefined, handle)
    _ <- Resource.eval(IO {
      loop.watch(display, Ready.Wayland)
      loop.watch(child.fd, Ready.Pty)
      pidfd.foreach(fd => loop.watch(fd, Ready.ChildExit))
      config.foreach(w => loop.watch(w.fd, Ready.Config))
    })
  } yield loop
}
