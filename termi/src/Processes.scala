package termi

import cats.effect.{FileDescriptorPoller, IO, Resource}
import cats.effect.std.Supervisor
import fs2.Stream
import java.io.{File, IOException}
import scala.concurrent.duration.*
import scala.scalanative.posix.{errno as errors, signal, stdlib, unistd}
import scala.scalanative.posix.fcntl.*
import scala.scalanative.posix.spawn.*
import scala.scalanative.posix.sys.wait.*
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.bindings.Linux
import termi.config.Options

final class ExecError(program: String, code: Int)
    extends IOException(
      s"cannot execute $program",
      Descriptors.failure("posix_spawn", code),
    ) {
  val status: Int = if (code == errors.ENOENT) 127 else 126
}

final class Child(val pid: Int, val fd: Int) {
  def resize(grid: Grid): Unit = Processes.resize(fd, grid)
  def status(): Option[Int] = Processes.status(pid)
}

object Processes {
  import Descriptors.failure

  private def vector(values: List[String])(using Zone): Ptr[CString] = {
    val ptr = alloc[CString](values.length + 1)
    values.zipWithIndex.foreach { (v, i) => ptr(i) = toCString(v) }
    ptr(values.length) = null
    ptr
  }

  private def bundledTerminfo: Option[(String, String)] = {
    val executable = new File("/proc/self/exe").getCanonicalFile
    val dir = new File(executable.getParentFile, "terminfo")
    val path = dir.getPath
    val inherited = Option(System.getenv("TERMINFO_DIRS")).getOrElse("")
    // An empty TERMINFO_DIRS component retains the system database.
    Option.when(
      !path.contains(':') && !inherited.split(':').contains(path) &&
        new File(dir, "t/termi").isFile
    )("TERMINFO_DIRS" -> s"$path:$inherited")
  }

  private def environment(options: Options)(using Zone): Ptr[CString] = {
    val defaults = Map(
      "TERM" -> "termi",
      "COLORTERM" -> "truecolor",
      "TERM_PROGRAM" -> "termi",
      "TERM_PROGRAM_VERSION" -> Version,
    )
    val configured = defaults ++ options.env
    val database =
      if (
        configured("TERM") == "termi" && !configured.contains("TERMINFO_DIRS")
      )
        bundledTerminfo
      else None
    val values =
      configured ++ database ++ options.shell.directory.map("PWD" -> _)
    val remove = values.keySet ++ Set("WAYLAND_SOCKET", "LINES", "COLUMNS")
    val inherited = unistd.environ
    var count = 0
    while (inherited(count) != null) count += 1
    val env = alloc[CString](count + values.size + 1)
    var n = 0
    var i = 0
    while (i < count) {
      val entry = inherited(i)
      val name = fromCString(entry).takeWhile(_ != '=')
      if (!remove(name)) {
        env(n) = entry
        n += 1
      }
      i += 1
    }
    values.foreach { (key, value) =>
      env(n) = toCString(s"$key=$value")
      n += 1
    }
    env(n) = null
    env
  }

  /** Opening the slave without O_NOCTTY in a new session makes it the
   *  controlling terminal.
   */
  private def spawn(
      program: String,
      args: List[String],
      device: CString,
      env: Ptr[CString],
      directory: Option[String],
      path: Option[String],
  )(using Zone): Int = {
    val pid = stackalloc[Int]()
    val attr = stackalloc[posix_spawnattr_t]()
    val files = stackalloc[posix_spawn_file_actions_t]()
    val argv = vector(program :: args)
    def requireSuccess(rc: Int): Unit =
      if (rc != 0) throw failure("posix_spawn setup", rc)

    requireSuccess(posix_spawnattr_init(attr))
    try {
      // Linux sigset_t is opaque and uses 1024 bits of aligned storage.
      val signals = stackalloc[Long](16).asInstanceOf[Ptr[signal.sigset_t]]
      signal.sigfillset(signals)
      requireSuccess(posix_spawnattr_setsigdefault(attr, signals))
      signal.sigemptyset(signals)
      requireSuccess(posix_spawnattr_setsigmask(attr, signals))
      val flags =
        POSIX_SPAWN_SETSID | POSIX_SPAWN_SETSIGMASK | POSIX_SPAWN_SETSIGDEF
      requireSuccess(posix_spawnattr_setflags(attr, flags.toShort))
      requireSuccess(posix_spawn_file_actions_init(files))
      try {
        directory.foreach(dir =>
          requireSuccess(
            Linux.posix_spawn_file_actions_addchdir_np(files, toCString(dir))
          )
        )
        requireSuccess(
          posix_spawn_file_actions_addopen(files, 0, device, O_RDWR, 0.toUInt)
        )
        requireSuccess(posix_spawn_file_actions_adddup2(files, 0, 1))
        requireSuccess(posix_spawn_file_actions_adddup2(files, 0, 2))
        requireSuccess(Linux.posix_spawn_file_actions_addclosefrom_np(files, 3))

        // spawnp uses the parent's PATH. Resolve relative entries after the child's chdir.
        val result = path match {
          case Some(search) if !program.contains('/') =>
            val dirs = search.split(":", -1).iterator
            var result = errors.ENOENT
            var denied = false
            while (
              dirs.hasNext && (result == errors.ENOENT || result == errors.ENOTDIR || result == errors.EACCES)
            ) {
              val dir = dirs.next()
              val file = if (dir.isEmpty) program else s"$dir/$program"
              result = posix_spawn(pid, toCString(file), files, attr, argv, env)
              if (result == errors.EACCES) denied = true
            }
            if (denied && (result == errors.ENOENT || result == errors.ENOTDIR))
              errors.EACCES
            else result
          case _ => posix_spawnp(pid, argv(0), files, attr, argv, env)
        }
        if (result != 0) throw new ExecError(program, result)
        !pid
      } finally posix_spawn_file_actions_destroy(files)
    } finally posix_spawnattr_destroy(attr)
  }

  def resize(fd: Int, grid: Grid): Unit = {
    val size = stackalloc[Linux.WindowSize]()
    size._1 = grid.rows.toShort
    size._2 = grid.cols.toShort
    size._3 = grid.textWidth.toShort
    size._4 = grid.textHeight.toShort
    val setWindowSize = 0x5414 // Linux TIOCSWINSZ
    if (
      Linux.ioctl(
        fd,
        setWindowSize.toUSize,
        size,
      ) < 0 && errors.errno != errors.EIO
    )
      throw failure("TIOCSWINSZ")
  }

  def shell(options: Options, grid: Grid): Resource[IO, Child] = for {
    fd <- Descriptors.own("open PTY")(
      stdlib.posix_openpt(O_RDWR | O_NOCTTY | O_CLOEXEC | O_NONBLOCK)
    )
    child <- Resource.make(IO.blocking {
      Zone {
        if (stdlib.grantpt(fd) != 0 || stdlib.unlockpt(fd) != 0)
          throw failure("unlock PTY")
        val slave = stackalloc[Byte](128)
        val rc = Linux.ptsname_r(fd, slave, 128.toUSize)
        if (rc != 0) throw failure("ptsname_r", rc)
        resize(fd, grid)
        val shell = options.shell
        val program = shell.program
          .orElse(Option(System.getenv("SHELL")).filter(_.nonEmpty))
          .getOrElse("/bin/sh")
        val pid = spawn(
          program,
          shell.args,
          slave,
          environment(options),
          shell.directory,
          options.env.get("PATH"),
        )
        new Child(pid, fd)
      }
    })(child => stop(child.pid))
  } yield child

  def status(pid: Int): Option[Int] = {
    val code = stackalloc[Int]()
    val rc = waitpid(pid, code, WNOHANG)
    if (rc == 0 || (rc < 0 && errors.errno == errors.EINTR)) None
    else if (rc < 0 && errors.errno == errors.ECHILD) Some(0)
    else if (rc < 0) throw failure("waitpid")
    else if (WIFEXITED(!code)) Some(WEXITSTATUS(!code))
    else Some(128 + WTERMSIG(!code))
  }

  private def stop(pid: Int): IO[Unit] =
    IO(status(pid)).flatMap {
      case Some(_) => IO.unit
      case None =>
        IO(signal.kill(pid, signal.SIGHUP)) *>
          reap(pid).timeoutTo(
            100.millis,
            IO.blocking {
              // A child can exit between the timeout and this fallback.
              if (status(pid).isEmpty) {
                signal.kill(pid, signal.SIGKILL)
                while (
                  waitpid(pid, null, 0) < 0 && errors.errno == errors.EINTR
                ) ()
              }
            },
          )
    }

  def descriptor(pid: Int): Resource[IO, Option[Int]] =
    Resource.make(IO {
      val fd = Linux.pidfd_open(pid, 0)
      Option.when(fd >= 0)(fd)
    })(fd => IO(fd.foreach(n => unistd.close(n))))

  private def reap(pid: Int): IO[Unit] = descriptor(pid).use {
    case Some(fd) =>
      FileDescriptorPoller.get.flatMap { p =>
        p.registerFileDescriptor(fd, true, false).use { h =>
          h.pollReadRec[Unit, Unit](())(_ =>
            IO(status(pid).map(_ => ()).toRight(()))
          )
        }
      }
    case None =>
      Stream
        .repeatEval(IO(status(pid)))
        .spaced(200.millis)
        .unNone
        .head
        .compile
        .drain
  }

  /** Cancel only the waiter on close. The desktop application can outlive us.
   */
  def openUrl(url: vt.WebUrl, supervisor: Supervisor[IO]): IO[Unit] =
    IO.uncancelable { _ =>
      IO.blocking {
        Zone {
          spawn(
            "xdg-open",
            List(url.value),
            c"/dev/null",
            unistd.environ,
            None,
            None,
          )
        }
      }.flatMap(pid => supervisor.supervise(reap(pid)).void)
    }.handleErrorWith(e => IO(System.err.println(s"termi: ${e.getMessage}")))
}
