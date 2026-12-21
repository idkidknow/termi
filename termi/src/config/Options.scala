package termi.config

import termi.vt.{CursorShape, LinkUri}

final case class WindowOptions(
    title: String,
    appId: String,
    dynamicTitle: Boolean,
    columns: Int,
    rows: Int,
    paddingX: Int,
    paddingY: Int,
    mode: WindowMode,
    opacity: Double,
)

enum WindowMode {
  case Windowed, Maximized, Fullscreen
}

final case class FontOptions(
    family: String,
    size: Int,
    letterSpacing: Int,
    lineSpacing: Int,
    bold: Option[String],
    italic: Option[String],
    boldItalic: Option[String],
    ligatures: Boolean,
)

final case class Colors(
    foreground: Int,
    background: Int,
    cursor: Int,
    cursorTextOverride: Option[Int],
    selection: Int,
    selectionText: Int,
    bell: Int,
    preedit: Int,
    preeditUnderline: Int,
    palette: Array[Int],
) {
  def cursorText: Int = cursorTextOverride.getOrElse(background)

  private[termi] def sameAs(other: Colors): Boolean =
    copy(palette = other.palette) == other && palette.sameElements(
      other.palette
    )
}

final case class CursorOptions(
    shape: CursorShape,
    unfocused: CursorShape,
    blink: Boolean,
    intervalMs: Int,
    animationMs: Int,
)

final case class Scrolling(
    history: Int,
    lines: Int,
    onInput: Boolean,
    onOutput: Boolean,
)

final case class MouseOptions(
    copyOnSelect: Boolean,
    openLinks: Boolean,
    linkPrefixes: List[String],
    middlePaste: Boolean,
    doubleClickMs: Int,
    alternateScroll: Boolean,
    wheelZoom: Boolean,
)

final case class KeyboardOptions(
    ime: Boolean,
    repeat: Boolean,
    altSendsEscape: Boolean,
)

final case class ShellOptions(
    program: Option[String],
    args: List[String],
    directory: Option[String],
)

final case class Options(
    window: WindowOptions,
    font: FontOptions,
    colors: Colors,
    cursor: CursorOptions,
    scrolling: Scrolling,
    mouse: MouseOptions,
    keyboard: KeyboardOptions,
    osc52Write: Boolean,
    bellMs: Int,
    shell: ShellOptions,
    env: Map[String, String],
    keybindings: Shortcuts,
    timings: Boolean = false,
) {

  private[termi] def updated(next: Options): Options = next.copy(
    window = next.window.copy(
      appId = window.appId,
      columns = window.columns,
      rows = window.rows,
      mode = window.mode,
    ),
    colors = if (colors.sameAs(next.colors)) colors else next.colors,
    keyboard = next.keyboard.copy(ime = keyboard.ime),
    shell = shell,
    env = env,
    timings = timings,
  )
}

object Options {
  import Toml.Table
  import WindowMode.*

  private val defaultLinkPrefixes = List(
    "https://",
    "http://",
    "file:/",
    "ftp://",
    "ftps://",
    "ssh://",
    "sftp://",
    "mailto:",
    "tel:",
    "magnet:",
  )

  private def linkPrefixes(value: Toml.Value): List[String] = {
    val prefixes = value.strings
    prefixes.zipWithIndex.foreach { (prefix, i) =>
      if (!LinkUri.validPrefix(prefix))
        throw new ConfigError(
          s"${value.name}[$i]: expected a URI prefix such as 'https://' or 'mailto:'"
        )
    }
    prefixes.distinct
  }

  private def palette(t: Table, defaults: Int*): Array[Int] =
    List("black", "red", "green", "yellow", "blue", "magenta", "cyan", "white")
      .zip(defaults)
      .map((k, v) => t.color(k, v))
      .toArray

  private def colors(t: Table): Colors = {
    val fg = t.color("foreground", 0xd8dee9)
    val bg = t.color("background", 0x15191f)
    val normal = t.section("normal")(
      palette(
        _,
        0x252b33,
        0xe86b71,
        0x8fc88a,
        0xe4ba73,
        0x70a8ed,
        0xba95e8,
        0x61c9cb,
        0xc8ced8,
      )
    )
    val bright = t.section("bright")(
      palette(
        _,
        0x767f8e,
        0xff8e91,
        0xaae29d,
        0xffdb93,
        0x96c5ff,
        0xd9b1ff,
        0x8ae6e6,
        0xf6f7f9,
      )
    )
    Colors(
      fg,
      bg,
      t.color("cursor", 0xc6d5e9),
      t.take("cursor_text").map(_.color),
      t.color("selection_background", 0x394e68),
      t.color("selection_foreground", 0xffffff),
      t.color("bell", 0xf5c779),
      t.color("preedit_background", 0x30445e),
      t.color("preedit_underline", 0x82bcff),
      normal ++ bright,
    )
  }

  private def directory(value: Toml.Value): String = {
    val s = value.nonEmpty
    val path =
      if (s == "~" || s.startsWith("~/"))
        Cli.home.getOrElse(
          throw new ConfigError(s"${value.name}: HOME is unset")
        ) + s.drop(1)
      else s
    val dir = new java.io.File(path)
    if (!dir.isDirectory)
      throw new ConfigError(s"${value.name}: no such directory '$path'")
    dir.getCanonicalPath
  }

  private[config] def decode(root: Table): Options = Options(
    window = root.section("window") { t =>
      WindowOptions(
        t.text("title", "termi"),
        t.text("app_id", "termi"),
        t.bool("dynamic_title", true),
        t.int("columns", 90, 2, 500),
        t.int("rows", 26, 1, 300),
        t.int("padding_x", 6, 0, 256),
        t.int("padding_y", 6, 0, 256),
        t.take("mode")
          .fold[WindowMode](Windowed)(
            _.oneOf(
              "windowed" -> Windowed,
              "maximized" -> Maximized,
              "fullscreen" -> Fullscreen,
            )
          ),
        t.take("opacity").fold(1.0)(_.opacity),
      )
    },
    font = root.section("font") { t =>
      FontOptions(
        t.text("family", "monospace"),
        t.int("size", 16, 6, 64),
        t.int("letter_spacing", 0, 0, 32),
        t.int("line_spacing", 0, 0, 64),
        t.take("bold_family").map(_.nonEmpty),
        t.take("italic_family").map(_.nonEmpty),
        t.take("bold_italic_family").map(_.nonEmpty),
        t.bool("ligatures", false),
      )
    },
    colors = root.section("colors")(colors),
    cursor = root.section("cursor") { t =>
      import CursorShape.*
      CursorOptions(
        t.take("shape")
          .fold(Block)(
            _.oneOf("block" -> Block, "underline" -> Underline, "beam" -> Beam)
          ),
        t.take("unfocused_shape")
          .fold(Underline)(
            _.oneOf(
              "hidden" -> Hidden,
              "block" -> Block,
              "underline" -> Underline,
              "beam" -> Beam,
              "hollow" -> Hollow,
            )
          ),
        t.bool("blink", false),
        t.int("blink_interval_ms", 600, 100, 5000),
        t.section("animation") { a =>
          val duration = a.int("duration_ms", 60, 1, 1000)
          if (a.bool("enabled", false)) duration else 0
        },
      )
    },
    scrolling = root.section("scrolling") { t =>
      Scrolling(
        t.int("history", 5000, 0, 100000),
        t.int("lines_per_scroll", 3, 1, 100),
        t.bool("on_input", true),
        t.bool("on_output", false),
      )
    },
    mouse = root.section("mouse") { t =>
      MouseOptions(
        t.bool("copy_on_select", false),
        t.bool("open_links", true),
        t.take("link_prefixes").fold(defaultLinkPrefixes)(linkPrefixes),
        t.bool("middle_click_paste", true),
        t.int("double_click_ms", 350, 100, 1000),
        t.bool("alternate_scroll", true),
        t.bool("ctrl_wheel_zoom", true),
      )
    },
    keyboard = root.section("keyboard") { t =>
      KeyboardOptions(
        t.bool("ime", true),
        t.bool("repeat", true),
        t.bool("alt_sends_escape", true),
      )
    },
    osc52Write = root.section("clipboard")(_.bool("osc52_write", true)),
    bellMs = root.section("bell")(_.int("duration_ms", 90, 0, 5000)),
    shell = root.section("shell") { t =>
      ShellOptions(
        t.take("program").map(_.nonEmpty),
        t.take("args").fold(List.empty[String])(_.strings),
        t.take("working_directory").map(directory),
      )
    },
    env = root.section("env") { t =>
      val vars = t.strings
      vars.keysIterator.foreach { name =>
        if (name.isEmpty || name.contains('='))
          throw new ConfigError(s"env: invalid variable name '$name'")
      }
      vars
    },
    keybindings = root.section("keybindings")(Shortcuts.decode),
  )

  lazy val defaults: Options = decode(new Table)
}
