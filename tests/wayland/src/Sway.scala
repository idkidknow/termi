package termi.testing

import java.nio.file.Files
import scala.util.control.NonFatal
import Processes.*

object Sway {
  val width = 880
  val height = 460

  private def environment(
      runtime: os.Path,
      testFonts: Boolean,
  ): Map[String, String] = {
    val home = runtime / "config"
    os.makeDir(home)
    val fonts =
      if (testFonts)
        Map(
          "FONTCONFIG_FILE" -> sys.env("TERMI_TEST_FONTCONFIG"),
          "XDG_CACHE_HOME" -> (runtime / "cache").toString,
        )
      else Map.empty[String, String]
    (sys.env -- Seq(
      "DISPLAY",
      "WAYLAND_DISPLAY",
      "WAYLAND_SOCKET",
      "SWAYSOCK",
      "I3SOCK",
      "NIRI_SOCKET",
    )) ++ fonts ++
      Map(
        "XDG_RUNTIME_DIR" -> runtime.toString,
        "XDG_CONFIG_HOME" -> home.toString,
      )
  }

  private def socket(path: os.Path): Boolean =
    Files.exists(path.toNIO) && (Files
      .getAttribute(path.toNIO, "unix:mode")
      .asInstanceOf[Int] & 0xf000) == 0xc000

  def isolated[A](testFonts: Boolean)(body: Sway => A): A = temporary {
    runtime =>
      val rendering = sys.env.get("TERMI_TEST_DRM").filter(_.nonEmpty) match {
        case Some(node) =>
          Map("WLR_RENDERER" -> "gles2", "WLR_RENDER_DRM_DEVICE" -> node)
        case None =>
          Map("WLR_RENDERER" -> "pixman", "LIBGL_ALWAYS_SOFTWARE" -> "1")
      }
      val env = environment(runtime, testFonts) ++ rendering ++ Map(
        "WLR_BACKENDS" -> "headless",
        "WLR_LIBINPUT_NO_DEVICES" -> "1",
      )
      val config = runtime / "sway.conf"
      val log = runtime / "sway.log"
      os.write(
        config,
        s"""xwayland disable
default_border none
focus_follows_mouse no
output * mode ${width}x$height
seat seat0 fallback true
""",
      )
      val command = Seq("sway", "--unsupported-gpu", "-c", config.toString)
      using(
        builder(command, runtime, env)
          .redirectErrorStream(true)
          .redirectOutput(log.toIO)
          .start()
      ) { sway =>
        // Only hand out the display once both sockets belong to this private compositor.
        val uid = Files.getAttribute(runtime.toNIO, "unix:uid")
        val ipc = runtime / s"sway-ipc.$uid.${sway.pid()}.sock"
        def display =
          os.list(runtime).find(p => p.last.startsWith("wayland-") && socket(p))
        await(
          s"Sway sockets\n${os.read(log)}",
          timeoutMs = 20000,
          intervalMs = 10,
        ) {
          require(
            sway.isAlive,
            s"Headless Sway exited before startup\n${os.read(log)}",
          )
          socket(ipc) && display.nonEmpty
        }
        body(
          new Sway(
            env ++ Map(
              "WAYLAND_DISPLAY" -> display.get.last,
              "SWAYSOCK" -> ipc.toString,
            )
          )
        )
      }
  }

  def weston(): Unit = temporary { runtime =>
    val log = runtime / "weston.log"
    val result = os
      .proc(
        "weston",
        "--backend=headless",
        "--renderer=pixman",
        "--shell=kiosk",
        "--no-config",
        "--width=900",
        "--height=510",
        "--fake-seat",
        "--idle-time=0",
        s"--log=$log",
        "--",
        terminal,
        "--timings",
        "-e",
        "sh",
        "-c",
        "echo termi; sleep 1",
      )
      .call(
        env = environment(runtime, testFonts = true)
          .updated("LIBGL_ALWAYS_SOFTWARE", "1"),
        propagateEnv = false,
        stderr = os.Pipe,
        timeout = 15000,
        check = false,
      )
    val output = result.out.text() + result.err.text()
    print(output)
    assert(
      result.exitCode == 0 && output.contains("termi first-swap"),
      os.read(log),
    )
  }
}

final class Sway private (val env: Map[String, String]) {
  def call(
      args: Seq[String],
      cwd: os.Path = os.pwd,
      environment: Map[String, String] = env,
      input: Array[Byte] = Array.emptyByteArray,
      check: Boolean = true,
      timeoutMs: Int = 6000,
  ): os.CommandResult =
    os.proc(args)
      .call(
        cwd = cwd,
        env = environment,
        propagateEnv = false,
        stdin = input,
        stderr = os.Pipe,
        timeout = timeoutMs,
        check = check,
      )

  def run(args: String*): String = call(args).out.text()
  def bytes(args: String*): Array[Byte] = call(args).out.bytes

  def start(args: String*): Process = builder(args, os.pwd, env).start()

  def terminalProcess[A](
      work: os.Path,
      args: Seq[String],
      log: os.Path,
      environment: Map[String, String] = env,
  )(body: Process => A): A = {
    val command = terminal.toString +: args
    using(builder(command, work, environment).redirectError(log.toIO).start()) {
      p =>
        try body(p)
        catch {
          case NonFatal(error) =>
            System.err.println(s"${command.mkString(" ")}\n${os.read(log)}")
            val image = os.pwd / "out" / "wayland-failure.png"
            try {
              run("grim", image.toString)
              System.err.println(s"Captured $image")
            } catch {
              case NonFatal(capture) => error.addSuppressed(capture)
            }
            throw error
        }
    }
  }

  def persistentKeyboard[A](body: => A): A =
    using(start("wtype", "-s", "600000")) { _ =>
      await("keyboard seat") {
        ujson
          .read(run("swaymsg", "-t", "get_inputs"))
          .arr
          .exists(_("type").str == "keyboard")
      }
      body
    }

  def current(appId: String = "termi"): Option[ujson.Value] = {
    def find(node: ujson.Value): Option[ujson.Value] =
      if (node.obj.get("app_id").flatMap(_.strOpt).contains(appId)) Some(node)
      else
        (node("nodes").arr.iterator ++ node("floating_nodes").arr.iterator)
          .flatMap(find)
          .nextOption()
    find(ujson.read(run("swaymsg", "-t", "get_tree")))
  }

  def firstCommand(pid: Long, work: os.Path, timeoutMs: Int = 2000): Long = {
    require(
      current().exists(n => n("focused").bool && n("pid").num.toLong == pid),
      "Test terminal lost focus",
    )
    val marker = work / "early"
    using(start("wtype", "-s", "25", "pwd>early", "-k", "Return")) { keyboard =>
      await("first shell command", timeoutMs = timeoutMs, intervalMs = 2) {
        os.exists(marker) && os.read(marker).trim == work.toString
      }
      val stamp = System.nanoTime()
      finish(keyboard)
      stamp
    }
  }

  def window: ujson.Value =
    current().getOrElse(sys.error("Missing termi window"))
  def keys(args: String*): Unit = call(Seq("wtype", "-s", "100") ++ args)
  def command(text: String): Unit = keys(text, "-k", "Return")
  def hotkey(key: String): Unit =
    keys("-M", "ctrl", "-M", "shift", "-k", key, "-m", "shift", "-m", "ctrl")
  def cursor(args: String*): Unit = call(
    Seq("swaymsg", "seat", "seat0", "cursor") ++ args
  )
  def copy(text: String): Unit = {
    // The background clipboard owner keeps inherited pipes open after wl-copy returns.
    os.proc("wl-copy", "--type", "text/plain;charset=utf-8")
      .call(
        env = env,
        propagateEnv = false,
        stdin = text.getBytes("UTF-8"),
        stdout = os.Inherit,
        stderr = os.Inherit,
        timeout = 6000,
      )
  }
  def paste(): String = run("wl-paste", "-n")
  def screenshot(): Frame = Frame.parse(bytes("grim", "-t", "ppm", "-"))
  def waitForFrame(description: String)(matches: Frame => Boolean): Frame = {
    var frame = screenshot()
    if (!matches(frame))
      await(description) {
        frame = screenshot()
        matches(frame)
      }
    frame
  }
}
