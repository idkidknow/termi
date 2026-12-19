package termi

import cats.effect.{IO, Resource}
import java.io.IOException
import scala.annotation.tailrec
import scala.scalanative.libc.string.strerror
import scala.scalanative.posix.errno.*
import scala.scalanative.posix.fcntl.*
import scala.scalanative.posix.unistd
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.bindings.Linux

private[termi] object Descriptors {
  def failure(operation: String, code: Int = errno): IOException =
    new IOException(s"$operation: ${fromCString(strerror(code))}")

  def own(operation: String)(acquire: => Int): Resource[IO, Int] =
    Resource.make(IO {
      val fd = acquire
      if (fd < 0) throw failure(operation)
      fd
    })(fd => IO(unistd.close(fd)).void)

  def frame(length: Int): Resource[IO, Int] =
    own("memfd_create")(Linux.memfd_create(c"termi", 1)).evalTap { fd =>
      IO {
        if (unistd.ftruncate(fd, length.toSize) < 0) throw failure("ftruncate")
      }
    }

  def pipe(): (Int, Int) = {
    val fds = stackalloc[Int](2)
    if (unistd.pipe2(fds, O_CLOEXEC) < 0) throw failure("pipe2")
    (fds(0), fds(1))
  }

  def nonblocking(fd: Int): Unit = {
    val flags = fcntl(fd, F_GETFL, 0)
    if (flags < 0 || fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0)
      throw failure("fcntl")
  }

  /** Return 0 on EAGAIN and -1 on EOF, including EIO from a closed PTY. */
  @tailrec
  def read(fd: Int, buffer: Array[Byte]): Int = {
    val n = unistd.read(fd, buffer.at(0), buffer.length.toUSize)
    if (n > 0) n
    else if (n == 0 || errno == EIO) -1
    else if (errno == EAGAIN) 0
    else if (errno == EINTR) read(fd, buffer)
    else throw failure("read")
  }

  @tailrec
  def write(fd: Int, bytes: Array[Byte], offset: Int, length: Int): Int = {
    val n = unistd.write(fd, bytes.at(offset), length.toUSize)
    if (n >= 0) n
    else if (errno == EAGAIN) 0
    else if (errno == EINTR) write(fd, bytes, offset, length)
    else -1
  }
}
