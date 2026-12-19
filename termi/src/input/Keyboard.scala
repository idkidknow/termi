package termi.input

import cats.effect.{IO, Resource}
import scala.scalanative.libc.locale
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import termi.{MappedFile, Platform}
import termi.bindings.Xkb.*

final class Keyboard private (context: Context) {
  private final case class Layout(map: Keymap, state: State) {
    def close(): Unit = {
      xkb_state_unref(state)
      xkb_keymap_unref(map)
    }
  }
  private var layout = Option.empty[Layout]
  private var compose = Option.empty[Compose]

  def keymap(fd: Int, size: Int): IO[Unit] =
    MappedFile.map(fd, size, writable = false).use { bytes =>
      IO.blocking {
        val length = if (bytes(size - 1) == 0) size - 1 else size
        val map = Platform.handle(
          xkb_keymap_new_from_buffer(context, bytes, length.toUSize, 1, 0),
          "invalid XKB keymap",
        )
        val state = xkb_state_new(map)
        if (state == null) {
          xkb_keymap_unref(map)
          throw new java.io.IOException("cannot create XKB state")
        }
        compose.foreach(xkb_compose_state_reset)
        layout.foreach(_.close())
        layout = Some(Layout(map, state))
        locks = 0
      }
    }

  private var locks = 0
  def lockMods: Int = locks

  def modifiers(down: Int, latched: Int, locked: Int, group: Int): Int =
    layout.fold(0) { case Layout(_, state) =>
      xkb_state_update_mask(state, down, latched, locked, 0, 0, group)
      def flag(name: CString, bit: Int): Int =
        if (xkb_state_mod_name_is_active(state, name, 1 << 3) > 0) bit else 0
      locks = flag(c"Lock", 64) | flag(c"Mod2", 128)
      flag(c"Shift", Keys.Shift) | flag(c"Control", Keys.Ctrl) |
        flag(c"Mod1", Keys.Alt) | flag(c"Mod4", Keys.Super)
    }

  // XKB's evdev keycodes start eight positions after Wayland's.
  def repeats(key: Int): Boolean =
    layout.exists(l => xkb_keymap_key_repeats(l.map, key + 8) != 0)

  // Keep Shift+1 tied to the unshifted key, including on non-US layouts.
  def kittyKey(key: Int, sym: Int): KittyKeys.Key = {
    val plain = layout.fold(0) { l =>
      val code = key + 8
      val group = xkb_state_key_get_layout(l.state, code)
      val symbols = stackalloc[Ptr[Int]]()
      if (xkb_keymap_key_get_syms_by_level(l.map, code, group, 0, symbols) == 1)
        xkb_keysym_to_utf32((!symbols).apply(0))
      else 0
    }
    val cp =
      if (plain > 0) plain else xkb_keysym_to_utf32(xkb_keysym_to_lower(sym))
    KittyKeys.Key(sym, cp, KittyKeys.baseKey(key))
  }

  def symbol(key: Int): Int = layout.fold(0) { l =>
    val sym = xkb_state_key_get_one_sym(l.state, key + 8)
    if (
      compose.isEmpty && (sym == 0xff20 || (sym >= 0xfe50 && sym <= 0xfe8c))
    ) {
      val language = locale.setlocale(locale.LC_CTYPE, null)
      val table = xkb_compose_table_new_from_locale(context, language, 0)
      if (table != null) {
        compose = Option(xkb_compose_state_new(table, 0))
        xkb_compose_table_unref(table)
      }
    }
    compose match {
      case Some(state) if xkb_compose_state_feed(state, sym) == 1 =>
        xkb_compose_state_get_status(state) match {
          case 1 => 0 // composing
          case 2 =>
            val result = xkb_compose_state_get_one_sym(state)
            xkb_compose_state_reset(state)
            result
          case 3 => xkb_compose_state_reset(state); 0 // cancelled
          case _ => sym
        }
      case _ => sym
    }
  }

  private def close(): Unit = {
    compose.foreach(xkb_compose_state_unref)
    layout.foreach(_.close())
    xkb_context_unref(context)
  }
}

object Keyboard {
  def open: Resource[IO, Keyboard] = Resource.make(IO {
    new Keyboard(Platform.handle(xkb_context_new(0), "cannot initialize XKB"))
  })(k => IO(k.close()))
}
