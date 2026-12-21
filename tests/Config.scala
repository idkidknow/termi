def main(): Unit = {
  val binary = os.pwd / "out" / "termi" / "nativeLink.dest" / "termi"
  val example = os.pwd / "config.example.toml"
  val work = os.temp.dir()
  val home = work / "home"
  val xdg = work / "xdg config"
  val fallback = home / ".config" / "termi" / "config.toml"
  val auto = xdg / "termi" / "config.toml"
  val manual = work / "手动.toml"
  val env = (sys.env - "WAYLAND_SOCKET" - "XDG_CONFIG_HOME") ++ Map(
    "HOME" -> home.toString,
    "WAYLAND_DISPLAY" -> (work / "absent").toString,
  )

  def run(
      flags: Seq[String],
      error: String = "",
      configHome: Option[String] = Some(xdg.toString),
  ): String = {
    val result = os
      .proc(binary, flags)
      .call(
        cwd = work,
        env = env ++ configHome.map("XDG_CONFIG_HOME" -> _),
        propagateEnv = false,
        timeout = 4000,
        check = false,
        stderr = os.Pipe,
      )
    val diagnostic = result.err.text()
    val status = if (error.isEmpty) 0 else 1
    assert(
      result.exitCode == status,
      s"$flags exited ${result.exitCode}: $diagnostic",
    )
    if (error.isEmpty) assert(diagnostic.isEmpty, diagnostic)
    else
      assert(
        diagnostic.contains(error) && !diagnostic.contains(
          "wl_display_connect"
        ),
        s"$flags expected $error: $diagnostic",
      )
    result.out.text()
  }

  def check(args: String*): String = run(args :+ "--check-config")
  def reject(message: String, args: String*): Unit =
    run(args :+ "--check-config", error = message)

  try {
    assert(check().contains("built-in defaults"))
    assert(run(Seq("--help")).contains("config.toml"))
    reject("absent.toml", "-c", "absent.toml")
    reject("expected", "-c", work.toString)
    os.proc("mkfifo", work / "pipe").call()
    reject("regular TOML file", "-c", "pipe")
    check("-c", example.toString)
    check("-c", "/dev/null")
    for (
      (flag, setting) <- Seq(
        "--font" -> "font.family",
        "--size" -> "font.size",
        "--title" -> "window.title",
        "--geometry" -> "window.columns and window.rows",
      )
    ) run(Seq(flag, "19"), error = s"$setting in config.toml")
    run(Seq("--check-config", "-e", "ignored"), error = "invalid")
    reject("invalid", "-c", "/dev/null", "-c", manual.last)
    run(Seq("-c"), error = "invalid")

    os.write(fallback, "[font]\nsize = 20\n", createFolders = true)
    for (location <- Seq(None, Some("relative")))
      assert(
        run(Seq("--check-config"), configHome = location)
          .contains(fallback.toString)
      )
    assert(check().contains("built-in defaults"))
    os.write(auto, "[font]\nsize = 0\n", createFolders = true)
    reject("font.size")
    assert(run(Seq("--help")).contains("--version"))
    val version = os.read(os.pwd / "VERSION").trim
    for (flag <- Seq("--version", "-V"))
      assert(run(Seq(flag)) == s"termi $version\n")

    os.write(
      manual,
      """# Unicode, inline tables, dotted keys and comments
window = {title = "终端 #1", opacity = 0.5, padding_x = 0}
font.size = 0x12
colors.normal.red = '#aBc123'
keybindings.toggle_fullscreen = []
keybindings.zoom_in = ["Ctrl++", "Alt+=", "Super+Shift+F8",]
keybindings.previous_prompt = ["F7", "Ctrl+Shift+Up"]
keybindings.next_prompt = "F8"
keybindings.previous_failed_command = []
keybindings.copy_last_output = "F9"
keybindings.copy_working_directory = "F10"
shell.args = ["--login", "a b", 'literal $HOME']
mouse.link_prefixes = ["HTTPS://", "my.app-v2+test://open/", "mailto:"]
shell.working_directory = "~"
env.TEST = "some ☃"
""",
    )
    assert(check("--config", manual.last).contains(manual.last))
    os.write.over(
      manual,
      """
window.mode = "maximized"
window.opacity = 0
window.rows = 1
window.columns = 2
font.ligatures = true
font.bold_family = "monospace"
font.italic_family = "monospace"
font.bold_italic_family = "monospace"
colors.cursor_text = "#ffffff"
cursor.unfocused_shape = "hollow"
cursor.blink_interval_ms = 5000
cursor.animation.enabled = true
cursor.animation.duration_ms = 1000
scrolling.history = 0
mouse.open_links = false
mouse.link_prefixes = []
clipboard.osc52_write = false
bell.duration_ms = 0
keybindings.copy = "F11"
keybindings.toggle_fullscreen = []
shell.working_directory = "."
""",
    )
    check("-c", manual.last)
    os.write.over(manual, "[cursor.animation]\nduration_ms = 1\n")
    check("-c", manual.last)
    os.write.over(auto, "")
    assert(check().contains(auto.toString))

    val invalid = Seq(
      "[font\nsize=10" -> manual.last,
      "font.size=12\nfont.size=20" -> manual.last,
      "font.size=63.5" -> "font.size",
      "font.size=65" -> "font.size",
      "font.size=true" -> "font.size",
      "font.ligatures=\"yes\"" -> "font.ligatures",
      "mouse.open_links=\"yes\"" -> "mouse.open_links",
      "mouse.link_prefixes=\"ssh://\"" -> "mouse.link_prefixes",
      "mouse.link_prefixes=['https://', 1]" -> "mouse.link_prefixes[1]",
      "mouse.link_prefixes=['']" -> "mouse.link_prefixes[0]",
      "mouse.link_prefixes=['http']" -> "mouse.link_prefixes[0]",
      "mouse.link_prefixes=['a_b://']" -> "mouse.link_prefixes[0]",
      "mouse.link_prefixes=['1app:']" -> "mouse.link_prefixes[0]",
      "mouse.link_prefixes=['app:bad prefix']" -> "mouse.link_prefixes[0]",
      "clipboard.osc52_write=\"true\"" -> "clipboard.osc52_write",
      "clipboard.osc52_read=true" -> "clipboard.osc52_read",
      "font.szie=12" -> "font.szie",
      "[fontt]" -> "fontt",
      "font=42" -> "font",
      "font.family=\"\"" -> "font.family",
      "window.title=\"a\\u0000b\"" -> "window.title",
      "window.rows=0" -> "window.rows",
      "window.padding_y=-1" -> "window.padding_y",
      "window.opacity=nan" -> "window.opacity",
      "window.opacity=1.01" -> "window.opacity",
      "window.mode=\"bad\"" -> "window.mode",
      "colors.normal.green=\"#abc\"" -> "colors.normal.green",
      "colors.bright.blue=\"#zzzzzz\"" -> "colors.bright.blue",
      "colors.foreground=12" -> "colors.foreground",
      "scrolling.history=-1" -> "scrolling.history",
      "cursor.shape=\"bad\"" -> "cursor.shape",
      "cursor.blink=\"true\"" -> "cursor.blink",
      "cursor.animation.enabled=1" -> "cursor.animation.enabled",
      "cursor.animation.duration_ms=0" -> "cursor.animation.duration_ms",
      "cursor.animation.duration_ms=1001" -> "cursor.animation.duration_ms",
      "cursor.animation.duration_ms=1.5" -> "cursor.animation.duration_ms",
      "shell.args=[\"a\", 3]" -> "shell.args",
      "shell.working_directory=\"missing-dir\"" -> "shell.working_directory",
      "env.FOO=false" -> "env.FOO",
      "env.\"A=B\"=\"test\"" -> "env",
      "env.\"A\\u0000B\"=\"test\"" -> "NUL",
      "keybindings.copy=\"Fake+C\"" -> "keybindings.copy",
      "keybindings.copy=\"Ctrl+InvalidKeyName\"" -> "keybindings.copy",
      "keybindings.copy=\"Ctrl+\"" -> "keybindings.copy",
      "keybindings.copy=\"\"" -> "keybindings.copy",
      "keybindings.copy=\"Ctrl+Ctrl+Q\"" -> "keybindings.copy",
      "keybindings.copy=\"F11\"" -> "already bound",
      "keybindings.paste=[\"Shift+Ctrl+C\"]" -> "already bound",
      "keybindings.next_prompt=\"Ctrl+Shift+Up\"" -> "already bound",
      "keybindings.copy_working_directory=\"Ctrl+Shift+O\"" -> "already bound",
      "keybindings.unknown=[]" -> "keybindings.unknown",
    )
    for ((text, field) <- invalid) {
      os.write.over(manual, text)
      reject(field, "-c", manual.last)
    }
    os.write.over(
      manual,
      "window.title = \"".getBytes ++ Array(0xff.toByte, '"'.toByte),
    )
    reject(manual.last, "-c", manual.last)
    println(
      "TOML defaults, paths, UTF-8, overrides, CLI, validation and diagnostics passed"
    )
  } finally os.remove.all(work)
}
