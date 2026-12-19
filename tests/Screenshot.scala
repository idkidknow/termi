//| moduleDeps: [//tests.wayland]

import termi.testing.Sway
import termi.testing.Processes.*

private def sample: String = {
  val prompt = "\u001b[38;2;132;208;174m~\u001b[0m \u001b[34m❯\u001b[0m "
  val reset = "\u001b[0m"
  val page = new StringBuilder("\u001b[2J\u001b[H")
  page
    .append(prompt)
    .append("echo \"$TERM · $COLORTERM\"\ntermi · truecolor\n\n")
  page.append(prompt).append("cat demo.ansi\n")
  page.append("Hello, Wayland!   你好，世界！  こんにちは   안녕하세요   café   λ → ∞\n\n")
  page.append("┌───────────────┬───────────┬───────────────┐\n")
  page.append("│  Scala Native │  Wayland  │  OpenGL ES 2  │\n")
  page.append("└───────────────┴───────────┴───────────────┘\n")
  val styles = Seq(
    1 -> "Bold",
    3 -> "Italic",
    4 -> "Underline",
    9 -> "Strike",
    7 -> " Reverse ",
  )
  page
    .append(
      styles.map((code, text) => s"\u001b[${code}m$text$reset").mkString("    ")
    )
    .append("\n\n")
  for (offset <- Seq(40, 100)) {
    for (i <- 0 until 8) page.append(s"\u001b[${offset + i}m         ")
    page.append(reset).append("\n")
  }
  for (i <- 0 until 72)
    page.append(s"\u001b[48;2;${96 + i * 2};${204 - i * 2};${239 - i}m ")
  page.append(reset).append("\n\n").append(prompt).result()
}

def main(): Unit = Sway.isolated(testFonts = true) { sway =>
  temporary { work =>
    os.write(work / "page", sample)
    os.write(
      work / "config.toml",
      """font.family = "JetBrains Mono"
font.size = 18
window.padding_x = 32
window.padding_y = 24
""",
    )
    val args =
      Seq("-c", "config.toml", "--timings", "-e", probe.toString, "page")
    val log = work / "timings"
    sway.terminalProcess(work, args, log) { term =>
      await("GLES frame", timeoutMs = 15000)(seen(log, "first-swap"))
      sway.persistentKeyboard {
        await("focused cursor")(sway.window("focused").bool)
        Thread.sleep(200)
        sway.run("grim", (os.pwd / "out" / "termi.png").toString)
        sway.keys("-k", "Return")
        finish(term)
      }
    }
  }
}
