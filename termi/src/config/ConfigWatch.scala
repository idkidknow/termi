package termi.config

import cats.effect.{FiberIO, IO, Resource}
import java.io.File
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.Files
import scala.scalanative.posix.fcntl.{O_CLOEXEC, O_NONBLOCK}
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.{Clock, Descriptors, Ready}
import termi.bindings.Linux

/** Only the event loop may install a reload result. */
private[termi] final class ConfigWatch private (val fd: Int, file: File) {
  import ConfigWatch.*
  private var names = Map.empty[Int, List[File]]
  private lazy val buffer = new Array[Byte](4096)
  private lazy val events =
    ByteBuffer.wrap(buffer).order(ByteOrder.nativeOrder())
  private var due = Long.MaxValue
  private var reopened = false
  private var unclosed = Option.empty[File]
  private lazy val reader = new Toml.Reload
  private var loading = Option.empty[FiberIO[Loaded]]

  // Watch the nearest existing parent so atomic saves and new directories are visible.
  private def register(): Map[Int, List[File]] = {
    val real = file.getCanonicalFile
    // Replacing a symlink changes its parent entry, outside the target watch.
    val targets =
      if (real == file) Set(file)
      else {
        val links = Iterator
          .iterate(file.getParentFile)(_.getParentFile)
          .takeWhile(_ != null)
          .filter(f => Files.isSymbolicLink(f.toPath))
        Set(file, real) ++ links
      }
    targets.iterator
      .map { target =>
        var entry = target
        while (
          entry.getParentFile.getParentFile != null && !entry.getParentFile.isDirectory
        )
          entry = entry.getParentFile
        val wd = Zone {
          Linux.inotify_add_watch(fd, toCString(entry.getParent), Mask.toUInt)
        }
        if (wd < 0) throw Descriptors.failure("inotify_add_watch")
        wd -> entry
      }
      .toList
      .groupMap(_._1)(_._2)
  }

  private def collect(): Unit = {
    // Level-triggered epoll will return any events left after this batch.
    val count = Descriptors.read(fd, buffer)
    var pos = 0
    while (pos < count) {
      val wd = events.getInt(pos)
      val mask = events.getInt(pos + 4)
      val len = events.getInt(pos + 12)
      val watched = names.get(wd)
      val entry =
        if (len == 0) None
        else
          watched.flatMap { files =>
            val name = fromCString(buffer.at(pos + 16))
            files.find(_.getName == name)
          }
      // An event can arrive on a new watch before register() returns.
      val pending = len > 0 && watched.isEmpty && loading.isDefined
      // O_TRUNC can make a file empty before IN_MODIFY arrives. Pause an
      // earlier save, but never schedule a reload for our own read.
      if ((mask & (Open | CloseRead)) != 0) {
        if (entry.isDefined && due != Long.MaxValue)
          reopened = (mask & Open) != 0
      } else if (
        entry.isDefined || pending || (mask & (Moved | Deleted | Overflow)) != 0
      ) {
        reopened = false
        val writing = (mask & (Create | Modify)) != 0 && (mask & IsDir) == 0
        unclosed = if (writing) entry else None
        due = Clock.now() + 50000000L
      }
      pos += 16 + len
    }
  }

  def deadline: Long = if (loading.isDefined || reopened) Long.MaxValue else due

  def await(events: IO[Int]): IO[Int] = loading match {
    case None => events
    case Some(fiber) =>
      IO.race(fiber.join, events).map(_.fold(_ => Ready.Reloaded, identity))
  }

  def tick(mask: Int): IO[Option[Options]] = {
    if ((mask & Ready.Config) != 0) collect()
    if ((mask & Ready.Reloaded) != 0) {
      val fiber = loading.get
      loading = None
      fiber.joinWithNever.flatMap { result =>
        names.keysIterator
          .filterNot(result.names.contains)
          .foreach(wd => Linux.inotify_rm_watch(fd, wd))
        names = result.names
        // A later save supersedes even a valid in-flight result.
        collect()
        if (due != Long.MaxValue) IO.pure(None)
        else result.options.fold(e => warning(e).as(None), IO.pure)
      }
    } else if (deadline != Long.MaxValue && Clock.now() >= due) {
      due = Long.MaxValue
      val previous = names
      val waitForClose = unclosed
      val load = IO
        .blocking(register())
        .handleErrorWith(e => warning(e).as(previous))
        .flatMap { next =>
          IO.blocking {
            // Symlink creation has no matching CLOSE_WRITE.
            if (waitForClose.exists(f => !Files.isSymbolicLink(f.toPath))) None
            else Some(reader(file.getPath))
          }.attempt
            .map(Loaded(next, _))
        }
      IO.uncancelable(_ =>
        load.start.flatMap { fiber =>
          IO {
            loading = Some(fiber)
            None
          }
        }
      )
    } else IO.pure(None)
  }

  private def stop = IO.defer(loading.fold(IO.unit)(_.cancel))
}

private[termi] object ConfigWatch {
  private case class Loaded(
      names: Map[Int, List[File]],
      options: Either[Throwable, Option[Options]],
  )
  private val Modify = 0x002
  private val CloseWrite = 0x008
  private val CloseRead = 0x010
  private val Open = 0x020
  private val MovedTo = 0x080
  private val Create = 0x100
  private val Deleted = 0x400
  private val Moved = 0x800
  private val Overflow = 0x4000
  private val IsDir = 0x40000000
  private val Mask =
    Modify | CloseWrite | CloseRead | Open | MovedTo | Create | Deleted | Moved

  def warning(error: Throwable): IO[Unit] =
    IO.blocking(
      System.err.println("termi: configuration reload: " + error.getMessage)
    )

  def open(path: Option[String]): Resource[IO, Option[ConfigWatch]] =
    path.filterNot(_ == "/dev/null") match {
      case None => Resource.pure(None)
      case Some(p) =>
        val watch = for {
          fd <- Descriptors.own("inotify_init1")(
            Linux.inotify_init1(O_NONBLOCK | O_CLOEXEC)
          )
          w <- Resource.make(IO.blocking {
            val watch = new ConfigWatch(fd, new File(p).getAbsoluteFile)
            watch.names = watch.register()
            watch
          })(_.stop)
        } yield w
        watch.attempt.evalMap {
          case Left(e) => warning(e).as(None)
          case Right(w) => IO.pure(Some(w))
        }
    }
}
