package termi

import cats.effect.{IO, Resource}
import scala.scalanative.libc.locale
import scala.scalanative.posix.{signal, time}
import scala.scalanative.unsafe.*

object Platform {
  def checked[A](value: A, valid: A => Boolean, what: String): A = {
    if (!valid(value)) throw new java.io.IOException(what)
    value
  }

  def handle[A](ptr: Ptr[A], what: String): Ptr[A] =
    checked(ptr, _ != null, what)

  def check(ok: Boolean, what: String): Unit =
    if (!ok) throw new java.io.IOException(what)

  def native[A](resource: String)(acquire: => Ptr[A])(
      release: Ptr[A] => Unit
  ): Resource[IO, Ptr[A]] =
    Resource.make(IO(handle(acquire, resource)))(ptr => IO(release(ptr)))

  def initialize(): Unit = {
    locale.setlocale(locale.LC_CTYPE, c"")
    // Fall back for C locales and missing locale archives without changing the child's environment.
    if (bindings.Linux.wcwidth('中') != 2)
      locale.setlocale(locale.LC_CTYPE, c"C.UTF-8")
    signal.signal(signal.SIGPIPE, signal.SIG_IGN)
  }
}

/** Share CLOCK_MONOTONIC with wp_presentation. Scala Native's nanoTime can
 *  differ.
 */
object Clock {
  def now(): Long = {
    val ts = stackalloc[time.timespec]()
    time.clock_gettime(time.CLOCK_MONOTONIC, ts)
    ts._1.toLong * 1000000000L + ts._2.toLong
  }
}

final class Timings(enabled: Boolean) {
  private val start = Clock.now()
  if (enabled) System.err.println(s"termi origin $start ns")
  def at(name: String, nanos: Long): Unit =
    if (enabled)
      System.err.println(s"termi $name ${(nanos - start) / 1000L} us")
  def mark(name: String): Unit = if (enabled) at(name, Clock.now())
}
