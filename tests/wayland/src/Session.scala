package termi.testing

import Processes.*

final class Session(sway: Sway, work: os.Path, device: Seat) {
  import sway.*

  def smoke(): Unit = {
    val invalid = Seq(
      Seq("--geometry", "0x2"),
      Seq("--size", "9999"),
      Seq("-e"),
      Seq("--unknown"),
    )
    for (flags <- invalid) {
      val result = call(terminal.toString +: flags, check = false)
      assert(
        result.exitCode != 0 && result.err.text().contains("termi:"),
        flags,
      )
    }
    val noWayland = env ++ Map(
      "WAYLAND_DISPLAY" -> (work / "missing-display").toString,
      "DISPLAY" -> ":0",
    )
    assert(
      call(Seq(terminal.toString, "--help"), environment = noWayland).out
        .text()
        .contains("termi")
    )
    val missing = call(
      Seq(terminal.toString, "-e", "true"),
      environment = noWayland,
      check = false,
    )
    assert(
      missing.exitCode != 0 && missing.err.text().contains("wl_display_connect")
    )
    val notFound = call(
      Seq(terminal.toString, "--", (work / "missing-command").toString),
      check = false,
    )
    assert(
      notFound.exitCode == 127 && notFound.err.text().contains("cannot execute")
    )
    val shell = work / "test shell"
    os.symlink(shell, probe)
    val captured = work / "env"
    terminalProcess(
      work,
      Nil,
      work / "default-shell.log",
      env ++ Map("SHELL" -> shell.toString, "TERM_PROGRAM_VERSION" -> "parent"),
    ) { term =>
      await("default shell to record its environment", timeoutMs = 15000) {
        os.exists(captured) || !term.isAlive
      }
      assert(
        os.exists(captured),
        "Default shell exited without recording its environment",
      )
      finish(term, timeout = 15)
      val version = os.read(os.pwd / "VERSION").trim
      assert(
        os.read.lines(captured) == Seq("termi", "truecolor", "termi", version)
      )
    }
    call(Seq(terminal.toString, "-e", probe.toString, "session"), work)
    println(
      "CLI validation, Wayland only, exec failure, default shell and PTY session passed"
    )
  }

  def terminfo(): Unit = {
    val launcher = work / "launch"
    os.symlink(launcher, terminal)
    val bundled = terminal / os.up / "terminfo"
    val clean =
      (env - "TERMINFO" - "TERMINFO_DIRS").updated("HOME", work.toString)
    def directories(
        environment: Map[String, String],
        settings: Seq[String] = Nil,
    ): String = {
      call(
        Seq(launcher.toString) ++ settings ++ Seq(
          "-e",
          probe.toString,
          "terminfo",
        ),
        work,
        environment,
      )
      os.read(work / "dirs")
    }
    val dirs = directories(clean)
    assert(dirs == s"$bundled:")
    val child =
      clean ++ Map("TERM" -> os.read(work / "term"), "TERMINFO_DIRS" -> dirs)
    def tput(args: String*): String =
      call("tput" +: args, work, child).out.text()
    val entry =
      call(Seq("infocmp", "-x", child("TERM")), work, child).out.text()
    assert(tput("colors").trim == "256")
    assert(tput("-T", "xterm-256color", "colors") == tput("colors"))
    assert(tput("setaf", "12") == "\u001b[94m")
    assert(tput("setab", "123") == "\u001b[48;5;123m")
    assert(tput("setrgbf", "17", "34", "51") == "\u001b[38;2;17;34;51m")
    tput("ccc")
    assert(
      tput("initc", "18", "1000", "500", "0") + tput(
        "oc"
      ) == "\u001b]4;18;rgb:FF/7F/00\u001b\\\u001b]104\u0007"
    )
    assert(
      tput("Sync", "1") + tput("Sync", "2") == "\u001b[?2026h\u001b[?2026l"
    )
    assert(tput("Smulx", "3") == "\u001b[4:3m")
    assert(tput("Ms", "c", "YQ==") == "\u001b]52;c;YQ==\u0007")
    assert(
      tput("Setulc", "1122867") + tput("Setulc1", "45") + tput("ol") ==
        "\u001b[58:2::17:34:51m\u001b[58:5:45m\u001b[59m"
    )
    val remote = work / "remote"
    call(
      Seq("tic", "-x", "-o", remote.toString, "-"),
      input = entry.getBytes("UTF-8"),
    )
    val installed = run("infocmp", "-x", "-A", remote.toString, "termi")
    assert(
      installed.linesIterator.drop(1).sameElements(entry.linesIterator.drop(1))
    )
    for (previous <- Seq(remote.toString, s"$bundled:$remote"))
      assert(
        directories(
          clean.updated("TERMINFO_DIRS", previous)
        ) == s"$bundled:$remote"
      )
    val config = work / "terminfo.toml"
    for (
      (assignment, expected) <- Seq(
        "TERM = \"xterm-256color\"" -> remote.toString,
        "TERMINFO_DIRS = \"/custom\"" -> "/custom",
      )
    ) {
      os.write.over(config, s"[env]\n$assignment\n")
      assert(
        directories(
          clean.updated("TERMINFO_DIRS", remote.toString),
          Seq("-c", config.toString),
        ) == expected
      )
    }
    println(
      "Bundled terminfo, colors, search path, overrides and portable installation passed"
    )
  }

  def editor(): Unit = {
    val log = work / "vim-trace"
    val args = Seq(
      "--timings",
      "-e",
      "vim",
      "-N",
      "-u",
      "NONE",
      "-n",
      "-i",
      "NONE",
      "-X",
      "--cmd",
      "set encoding=utf-8",
      "example.txt",
    )
    terminalProcess(work, args, log) { vim =>
      await("Vim startup")(seen(log, "first-swap"))
      keys("iScala Native", "-k", "Return", "中文", "-k", "Escape")
      command(":wq")
      finish(vim, timeout = 5)
      assert(os.read(work / "example.txt") == "Scala Native\n中文\n")
      println("Vim insert, Unicode, Escape and save passed")
    }
  }

  private def earlyInput(pid: Long, log: os.Path, start: Long): Unit = {
    await("presentation timestamp", intervalMs = 2)(
      seen(log, "termi presented ")
    )
    val observed = firstCommand(pid, work)
    await("first GL frame")(seen(log, "first-swap"))
    val lines = os.read.lines(log)
    val records = lines
      .flatMap(_.split(" ") match {
        case Array("termi", name, n, "us" | "ns") => Some(name -> n.toLong)
        case _ => None
      })
      .toMap
    val swap = records("origin") + records("first-swap") * 1000
    println(
      f"First shell command at ${(observed - start) / 1e6}%.1f ms, first GL swap at ${(swap - start) / 1e6}%.1f ms"
    )
    println(lines.find(_.startsWith("termi renderer ")).get)
  }

  private def inputMethod(): Unit = {
    command("read -r s; echo \"$s\" >ime")
    using(start("wtype", "-s", "1200")) { keyboard =>
      Thread.sleep(150)
      val screen = bytes("grim", "-")
      device.ime("p", active = true)
      Thread.sleep(100)
      assert(!screen.sameElements(bytes("grim", "-")), "Preedit is invisible")
      device.ime("c", active = true)
      Thread.sleep(100)
      finish(keyboard)
    }
    keys("-k", "Return")
    await("IME commit")(seen(work / "ime", "\n"))
    assert(os.read(work / "ime") == "中文输入\n")
  }

  private def dimensions(name: String): Seq[Int] = {
    val path = work / name
    await(s"PTY size after $name")(seen(path, "\n"))
    os.read(path).trim.split(" ").map(_.toInt).toList
  }

  private def resizeGrid(): Seq[Int] = {
    command("./pty sizes")
    await("window title")(window("name").str == "termi-test")
    val before = dimensions("before")
    keys("-M", "ctrl", "-k", "equal", "-m", "ctrl")
    val zoom = dimensions("zoom")
    await("reset window title")(window("name").str == "termi")
    assert(zoom.zip(before).exists(_ < _), (before, zoom))
    keys("-M", "ctrl", "-k", "0", "-m", "ctrl")
    assert(dimensions("reset") == before)
    run("swaymsg", "output * scale 1.25")
    val fractional = dimensions("fractional")
    run("swaymsg", "output * scale 2")
    val double = dimensions("double")
    run("swaymsg", "output * scale 1")
    assert(dimensions("restored") == before)
    assert(
      before
        .zip(fractional)
        .forall(_ > _) && fractional.zip(double).forall(_ > _),
      (before, fractional, double),
    )
    println(
      s"PTY grid at 1x, 1.25x, 2x and 1x: $before -> $fractional -> $double -> $before"
    )
    run("swaymsg", "output * mode 680x380")
    val after = dimensions("after")
    assert(after.zip(before).forall(_ < _), (before, after))
    after
  }

  private def selectionAndPaste(): Unit = {
    def copyWord(): Unit = {
      for (_ <- 0 until 2) {
        cursor("press", "button1")
        cursor("release", "button1")
      }
      hotkey("c")
    }
    copy("echo clipboard >paste")
    hotkey("v")
    keys("-k", "Return")
    await("clipboard")(seen(work / "paste", "\n"))
    assert(os.read(work / "paste").trim == "clipboard")
    command("printf '\\033[?1049h\\033[Halt'; sleep 0.1; printf '\\033[?1049l'")
    command("printf '\\033[2J\\033[Hcopyme value\\n'")
    Thread.sleep(100)
    cursor("set", "10", "15")
    copyWord()
    assert(paste() == "copyme")
    command("read -r s; echo \"$s\" >self")
    hotkey("v")
    keys("-k", "Return")
    await("self paste")(seen(work / "self", "\n"))
    assert(os.read(work / "self") == "copyme\n")
    command("printf '\\033[3J\\033[2J\\033[Hhistory\\n'; seq 1 40")
    keys("-M", "shift", "-k", "Home", "-m", "shift")
    copyWord()
    assert(paste() == "history")
    keys("-M", "shift", "-k", "End", "-m", "shift")
  }

  private def largePaste(): Unit = {
    command("./pty capture")
    await("raw mode")(os.exists(work / "raw"))
    cursor("set", "10", "15")
    cursor("press", "button1")
    cursor("release", "button1")
    val payload = "测试123\r\n" * 32000
    copy("\u001b\u0007" + payload)
    hotkey("v")
    await("large paste")(os.exists(work / "captured"))
    val mouse = "\u001b[<0;1;1M\u001b[<0;1;1m"
    val bracketed =
      "\u001b[200~" + payload.replace("\r\n", "\r") + "\u001b[201~"
    assert(os.read(work / "captured") == mouse + bracketed)
    run("wl-copy", "--clear")
  }

  def interactive(): Unit = {
    os.symlink(work / "pty", probe)
    val log = work / "trace"
    val started = System.nanoTime()
    val args = Seq("--timings", "-e", "bash", "--norc", "--noprofile")
    terminalProcess(work, args, log, env.updated("HISTFILE", "/dev/null")) {
      shell =>
        earlyInput(shell.pid(), log, started)
        keys("-k", "F11")
        await("fullscreen")(window("fullscreen_mode").num == 1)
        keys("-k", "F11")
        await("unfullscreen")(window("fullscreen_mode").num == 0)
        command("echo '测试 OK' >result")
        await("keyboard input")(seen(work / "result", "\n"))
        assert(os.read(work / "result") == "测试 OK\n")
        inputMethod()
        val after = resizeGrid()
        command("sleep 5; echo $? >interrupt")
        keys("-M", "ctrl", "-k", "c", "-m", "ctrl")
        command("echo resumed >ctrl")
        await("Ctrl+C", timeoutMs = 2000)(seen(work / "ctrl", "resumed"))
        selectionAndPaste()
        command("read -r s; echo \"$s\" >repeat")
        keys("-P", "x", "-s", "850", "-p", "x", "-k", "Return")
        await("repeat")(seen(work / "repeat", "\n"))
        val repeated = os.read(work / "repeat").trim
        assert(repeated.length > 1 && repeated.forall(_ == 'x'), repeated)
        largePaste()
        command("seq 1 50000; echo finished >bulk")
        await("bulk output")(seen(work / "bulk", "finished"))
        run("swaymsg", "output * scale 1.5")
        Thread.sleep(150)
        command("stty size >scaled")
        val scaled = dimensions("scaled")
        assert(scaled.zip(after).forall(_ < _), (after, scaled))
        command("exit 19")
        finish(shell, code = 19)
        println(
          "Keyboard, IME, OSC, fullscreen, zoom, resizing, repeat, signals, paste, history, bulk output and exit passed"
        )
    }
  }

  def windowClose(): Unit = {
    val marker = work / "pid"
    for (ignore <- Seq(false, true)) {
      os.remove(marker)
      terminalProcess(
        work,
        Seq("-e", probe.toString, "close", ignore.toString),
        work / "close-log",
      ) { term =>
        await("window before close")(os.exists(marker) && current().nonEmpty)
        val pid = os.read(marker).toLong
        run("swaymsg", "[app_id=termi]", "kill")
        finish(term)
        assert(!os.exists(os.root / "proc" / pid.toString), s"Leaked pid $pid")
      }
    }
    println("Window close reaped normal and HUP-ignoring children")
  }
}
