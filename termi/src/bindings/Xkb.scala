package termi.bindings

import scala.scalanative.unsafe.*

@extern
@link("xkbcommon")
private[termi] object Xkb {
  type Context = Ptr[Byte]
  type Keymap = Ptr[Byte]
  type State = Ptr[Byte]
  type ComposeTable = Ptr[Byte]
  type Compose = Ptr[Byte]

  def xkb_keysym_from_name(name: CString, flags: Int): Int = extern
  def xkb_keysym_to_lower(sym: Int): Int = extern
  def xkb_keysym_to_utf32(sym: Int): Int = extern
  def xkb_context_new(flags: Int): Context = extern
  def xkb_context_unref(context: Context): Unit = extern
  def xkb_keymap_new_from_buffer(
      context: Context,
      text: CString,
      size: CSize,
      format: Int,
      flags: Int,
  ): Keymap = extern
  def xkb_keymap_unref(map: Keymap): Unit = extern
  def xkb_keymap_key_repeats(map: Keymap, key: Int): Int = extern
  def xkb_state_new(map: Keymap): State = extern
  def xkb_state_unref(state: State): Unit = extern
  def xkb_state_update_mask(
      state: State,
      pressed: Int,
      latched: Int,
      locked: Int,
      downGroup: Int,
      latchedGroup: Int,
      group: Int,
  ): Int = extern
  def xkb_state_mod_name_is_active(
      state: State,
      name: CString,
      component: Int,
  ): Int = extern
  def xkb_state_key_get_layout(state: State, key: Int): Int = extern
  def xkb_keymap_key_get_syms_by_level(
      map: Keymap,
      key: Int,
      layout: Int,
      level: Int,
      result: Ptr[Ptr[Int]],
  ): Int = extern
  def xkb_state_key_get_one_sym(state: State, key: Int): Int = extern

  def xkb_compose_table_new_from_locale(
      context: Context,
      locale: CString,
      flags: Int,
  ): ComposeTable = extern
  def xkb_compose_table_unref(table: ComposeTable): Unit = extern
  def xkb_compose_state_new(table: ComposeTable, flags: Int): Compose = extern
  def xkb_compose_state_unref(state: Compose): Unit = extern
  def xkb_compose_state_reset(state: Compose): Unit = extern
  def xkb_compose_state_feed(state: Compose, sym: Int): Int = extern
  def xkb_compose_state_get_status(state: Compose): Int = extern
  def xkb_compose_state_get_one_sym(state: Compose): Int = extern
}
