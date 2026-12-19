package termi.config

import scala.scalanative.unsafe.*
import termi.bindings.Xkb.*
import termi.input.Keys.*

enum Action(val name: String, val defaults: String*) {
  case Copy extends Action("copy", "Ctrl+Shift+C")
  case Paste extends Action("paste", "Ctrl+Shift+V", "Shift+Insert")
  case PageUp extends Action("scroll_page_up", "Shift+PageUp")
  case PageDown extends Action("scroll_page_down", "Shift+PageDown")
  case Top extends Action("scroll_to_top", "Shift+Home")
  case Bottom extends Action("scroll_to_bottom", "Shift+End")
  case PreviousPrompt extends Action("previous_prompt", "Ctrl+Shift+Up")
  case NextPrompt extends Action("next_prompt", "Ctrl+Shift+Down")
  case PreviousFailure
      extends Action("previous_failed_command", "Ctrl+Shift+Home")
  case CopyLastOutput extends Action("copy_last_output", "Ctrl+Shift+O")
  case CopyDirectory extends Action("copy_working_directory", "Ctrl+Shift+D")
  case ZoomIn
      extends Action(
        "zoom_in",
        "Ctrl+equal",
        "Ctrl+plus",
        "Ctrl+Shift+plus",
        "Ctrl+KP_Add",
      )
  case ZoomOut extends Action("zoom_out", "Ctrl+minus", "Ctrl+KP_Subtract")
  case ResetZoom extends Action("reset_zoom", "Ctrl+0")
  case Fullscreen extends Action("toggle_fullscreen", "F11")
}

final case class Shortcuts private (private val bindings: Map[Long, Action]) {
  def lookup(sym: Int, mods: Int): Option[Action] =
    bindings.get(Shortcuts.chord(sym, mods))
}

object Shortcuts {
  private def chord(sym: Int, mods: Int): Long =
    (xkb_keysym_to_lower(sym).toLong << 4) | mods.toLong

  private def parse(action: Action, binding: String): Long = {
    def error(detail: String): Nothing =
      throw new ConfigError(s"keybindings.${action.name}: '$binding' $detail")
    val text = binding.trim
    val keys =
      if (text == "+" || text.endsWith("++")) text.dropRight(1) + "plus"
      else text
    var mods = 0
    var start = 0
    var sep = keys.indexOf('+')
    while (sep >= 0) {
      val mod = keys.substring(start, sep).trim
      val bit = mod.toLowerCase(java.util.Locale.ROOT) match {
        case "ctrl" | "control" => Ctrl
        case "alt" => Alt
        case "shift" => Shift
        case "super" => Super
        case _ => error(s"has unknown modifier '$mod'")
      }
      if ((mods & bit) != 0) error(s"repeats modifier '$mod'")
      mods |= bit
      start = sep + 1
      sep = keys.indexOf('+', start)
    }
    val key = keys.substring(start).trim
    if (key.isEmpty) error("is missing a key")
    val name = key.toLowerCase(java.util.Locale.ROOT) match {
      case "pageup" => "Page_Up"
      case "pagedown" => "Page_Down"
      case "enter" => "Return"
      case "esc" => "Escape"
      case _ => key
    }
    val sym =
      if (name.length == 1 && name.head >= '!' && name.head <= '~')
        name.head.toInt
      else Zone { xkb_keysym_from_name(toCString(name), 1) }
    if (sym == 0) error(s"has unknown key '$key'")
    chord(sym, mods)
  }

  private[config] def decode(t: Toml.Table): Shortcuts = {
    var byKey = Map.empty[Long, Action]
    Action.values.foreach { action =>
      val bindings = t.take(action.name).fold(action.defaults)(_.bindings)
      bindings.foreach { text =>
        val key = parse(action, text)
        byKey.get(key).foreach { other =>
          throw new ConfigError(
            s"keybindings.${action.name}: '$text' already bound to ${other.name}"
          )
        }
        byKey = byKey.updated(key, action)
      }
    }
    new Shortcuts(byKey)
  }
}
