package termi.testing

import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*

object Processes {
  val terminal = os.pwd / "out" / "termi" / "nativeLink.dest" / "termi"
  val probe = os.pwd / "out" / "tests" / "pty" / "nativeLink.dest" / "pty"
  val seat = os.pwd / "out" / "tests" / "nativeLink.dest" / "input"

  def temporary[A](body: os.Path => A): A = {
    val path = os.temp.dir()
    try body(path)
    finally os.remove.all(path)
  }

  def await(
      description: => String,
      timeoutMs: Int = 6000,
      intervalMs: Int = 25,
  )(ready: => Boolean): Unit = {
    val deadline = System.nanoTime() + timeoutMs * 1000000L
    while (!ready) {
      if (System.nanoTime() >= deadline)
        throw new AssertionError(s"Timed out waiting for $description")
      Thread.sleep(intervalMs)
    }
  }

  def builder(
      args: Seq[String],
      cwd: os.Path,
      env: Map[String, String],
  ): ProcessBuilder = {
    val pb = new ProcessBuilder(args.asJava).directory(cwd.toIO)
    pb.environment().clear()
    pb.environment().putAll(env.asJava)
    pb.redirectError(ProcessBuilder.Redirect.INHERIT)
  }

  def using[A](proc: Process)(body: Process => A): A =
    try body(proc)
    finally {
      if (proc.isAlive) {
        proc.destroy()
        if (!proc.waitFor(3, TimeUnit.SECONDS)) {
          proc.destroyForcibly()
          proc.waitFor()
        }
      }
      proc.getOutputStream.close()
      proc.getInputStream.close()
      proc.getErrorStream.close()
    }

  def finish(proc: Process, code: Int = 0, timeout: Int = 4): Unit = {
    val name = proc.info().command().orElse("process") + s" (pid ${proc.pid()})"
    assert(
      proc.waitFor(timeout, TimeUnit.SECONDS),
      s"$name did not exit within $timeout seconds",
    )
    assert(
      proc.exitValue == code,
      s"$name exited ${proc.exitValue}, expected $code",
    )
  }

  def seen(path: os.Path, value: String): Boolean =
    os.exists(path) && os.read(path).contains(value)

  def replace(source: os.Path, target: os.Path): Unit = {
    import java.nio.file.{Files, StandardCopyOption}
    Files.move(
      source.toNIO,
      target.toNIO,
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING,
    )
  }
}
