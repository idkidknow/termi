package termi.pty

import java.io.{ByteArrayOutputStream, EOFException}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths, StandardCopyOption}
import scala.scalanative.posix.{poll, unistd}
import scala.scalanative.posix.errno.*
import scala.scalanative.posix.termios.*
import scala.scalanative.posix.termiosOps.*
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.Descriptors
import termi.bindings.Linux

private object Tty {
  final case class Size(rows: Int, cols: Int, width: Int, height: Int) {
    def grid = s"$rows $cols\n"
    def report = s"\u001b[48;$rows;$cols;$height;${width}t"
  }

  def size(): Size = {
    val window = stackalloc[Linux.WindowSize]()
    val getWindowSize = 0x5413 // TIOCGWINSZ
    if (Linux.ioctl(0, getWindowSize.toUSize, window) < 0)
      throw Descriptors.failure("TIOCGWINSZ")
    Size(window._1, window._2, window._3, window._4)
  }

  def withMode[A](raw: Boolean)(body: => A): A = {
    val saved = stackalloc[termios]()
    val mode = stackalloc[termios]()
    if (tcgetattr(0, saved) != 0) throw Descriptors.failure("tcgetattr")
    !mode = !saved
    mode.c_lflag &= ~ECHO.toUInt
    if (raw) {
      mode.c_iflag &= ~(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON | INPCK).toUInt
      mode.c_oflag &= ~OPOST.toUInt
      mode.c_cflag = (mode.c_cflag & ~(CSIZE | PARENB).toUInt) | CS8.toUInt
      mode.c_lflag &= ~(ECHONL | ICANON | ISIG | IEXTEN).toUInt
      mode.c_cc(VMIN) = 1.toUByte
      mode.c_cc(VTIME) = 0.toUByte
    }
    if (tcsetattr(0, TCSANOW, mode) != 0) throw Descriptors.failure("tcsetattr")
    try body
    finally
      if (tcsetattr(0, TCSANOW, saved) != 0)
        throw Descriptors.failure("restore terminal")
  }

  def write(text: String): Unit = write(text.getBytes(UTF_8))

  def write(data: Array[Byte]): Unit = {
    var offset = 0
    while (offset < data.length) {
      val n = Descriptors.write(1, data, offset, data.length - offset)
      if (n <= 0) throw Descriptors.failure("write to PTY")
      offset += n
    }
  }

  def readable(timeoutMs: Int, watchOutput: Boolean = false): Boolean = {
    val events = stackalloc[poll.struct_pollfd](2)
    events(0)._1 = 0
    events(0)._2 = poll.POLLIN.toShort
    events(1)._1 = 1
    events(1)._2 = poll.POLLOUT.toShort
    val count = (if (watchOutput) 2 else 1).toUInt
    var result = poll.poll(events, count, timeoutMs)
    while (result < 0 && errno == EINTR)
      result = poll.poll(events, count, timeoutMs)
    if (result < 0) throw Descriptors.failure("poll")
    events(0)._3 != 0
  }

  def readExact(length: Int): String = {
    val data = new Array[Byte](length)
    var offset = 0
    while (offset < length) {
      require(readable(3000), s"PTY timeout after $offset of $length bytes")
      val n = unistd.read(0, data.at(offset), (length - offset).toUSize).toInt
      if (n == 0) throw new EOFException("PTY closed")
      if (n > 0) offset += n
      else if (errno != EINTR && errno != EAGAIN)
        throw Descriptors.failure("read from PTY")
    }
    new String(data, UTF_8)
  }

  def until(end: String): String = {
    val suffix = end.getBytes(UTF_8)
    val out = new ByteArrayOutputStream
    var matched = 0
    while (matched != suffix.length) {
      val next = System.in.read()
      if (next < 0) throw new EOFException(s"Expected $end")
      out.write(next)
      matched =
        if (next == suffix(matched)) matched + 1
        else if (next == suffix(0)) 1
        else 0
    }
    new String(out.toByteArray, UTF_8)
  }

  def save(name: String, content: String = ""): Unit = {
    val tmp = Paths.get(name + ".tmp")
    Files.write(tmp, content.getBytes(UTF_8))
    Files.move(
      tmp,
      Paths.get(name),
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING,
    )
  }

  def sendFile(name: String): Unit = write(Files.readAllBytes(Paths.get(name)))
}
