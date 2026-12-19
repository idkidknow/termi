package termi.vt

import termi.input.{Keys, KittyKeys}
import termi.input.KittyKeys.{Event, Key}

class KeyboardSuite extends VtSuite {
  import Keys.*

  test("keyboard negotiation is incremental and scoped to each screen") {
    val s = new Screen(20, 4, 0)
    def check(flags: Int): Unit = {
      s.split("\u001b[?u")
      assertEquals(s.drain(), s"\u001b[?${flags}u")
    }
    s.write("\u001b[2;3H\u001b[s\u001b[H")
    check(0)
    s.split("\u001b[>3u\u001b[=12;2u\u001b[=2;3u")
    check(13)
    s.split("\u001b[=1:2u\u001b[<1:2u\u001b[=31;4u")
    check(13)
    s.split("\u001b[>31u\u001b[?1049h")
    check(0)
    s.split("\u001b[>7u\u001b[?1049l")
    check(31)
    s.split("\u001b[<u")
    check(13)
    s.split("\u001b[?1049h")
    check(7)
    s.split("\u001b[!p\u001b[?1049l")
    check(0)
    s.write("\u001b[=255u")
    check(31)
    s.split("\u001b[>u")
    check(0)
    s.split("\u001b[<2u")
    check(0)
    s.write("\u001b[2;3H\u001b[s\u001b[H\u001b[?u\u001b[u\u001b[6n")
    assertEquals(s.drain(), "\u001b[?0u\u001b[2;3R")
  }

  test("mode stack evicts the oldest entry and resets on underflow and RIS") {
    val s = new Screen(20, 4, 0)
    for (n <- 1 to 20) s.write(s"\u001b[>${n}u")
    s.write("\u001b[<16u")
    assertEquals(s.page.keyboard.flags, 4)
    s.write("\u001b[<u")
    assertEquals(s.page.keyboard.flags, 0)
    s.write("\u001b[>1u\u001b[>3u\u001bc\u001b[<u")
    assertEquals(s.page.keyboard.flags, 0)
  }

  private val reports = new Reports(new Output)
  private def encode(
      sym: Int,
      mods: Int = 0,
      flags: Int = 3,
      event: Event = Event.Press,
      plain: Int = 0,
      base: Int = 0,
  ): String =
    KittyKeys.encode(
      reports,
      flags,
      Key(sym, if (plain == 0) sym else plain, base),
      mods,
      event,
    )

  test("disambiguation retains plain text, Tab, Enter and Backspace") {
    assertEquals(encode('i', Ctrl), "\u001b[105;5u")
    assertEquals(encode('M', Ctrl | Shift, plain = 'm'), "\u001b[109;6u")
    assertEquals(encode('[', Alt), "\u001b[91;3u")
    assertEquals(encode('a', Super), "\u001b[97;9u")
    assertEquals(encode('A', Shift, plain = 'a'), "A")
    assertEquals(encode(0x01004e2d), "中")
    assertEquals(encode(0xff1b), "\u001b[27u")
    assertEquals(encode(0xff09), "\t")
    assertEquals(encode(0xff0d), "\r")
    assertEquals(encode(0xff08), "\u007f")
    assertEquals(encode(0xff09, Ctrl, event = Event.Release), "")
    assertEquals(encode(0xffe3, Ctrl), "")
    assertEquals(encode('i', Ctrl, flags = 0), "\t")
    assertEquals(encode(0xffc0), "\u001b[13~")
    assertEquals(encode(0xff8d, Ctrl), "\u001b[57414;5u")
  }

  test("press, repeat and release include event types only when requested") {
    assertEquals(encode(0xff52), "\u001b[A")
    assertEquals(encode(0xff52, event = Event.Repeat), "\u001b[1;1:2A")
    assertEquals(encode(0xff52, Shift, event = Event.Release), "\u001b[1;2:3A")
    assertEquals(encode(0xff55, event = Event.Release), "\u001b[5;1:3~")
    assertEquals(encode('i', Ctrl, event = Event.Release), "\u001b[105;5:3u")
    assertEquals(encode('i', Ctrl, flags = 1, event = Event.Release), "")
    assertEquals(
      encode('i', Ctrl, flags = 1, event = Event.Repeat),
      "\u001b[105;5u",
    )
    assertEquals(encode(0xffe3, Ctrl, flags = 11), "\u001b[57442;5u")
    assertEquals(
      encode(0xffe3, flags = 11, event = Event.Release),
      "\u001b[57442;1:3u",
    )
  }

  test("alternate key codes, associated text, IME commits and paste") {
    assertEquals(
      encode('!', Shift, 31, plain = '1', base = '1'),
      "\u001b[49:33;2;33u",
    )
    assertEquals(encode('a', flags = 31), "\u001b[97;;97u")
    assertEquals(
      encode('a', flags = 31, event = Event.Repeat),
      "\u001b[97;1:2;97u",
    )
    assertEquals(
      encode('a', flags = 31, event = Event.Release),
      "\u001b[97;1:3u",
    )
    assertEquals(encode(0xff0d, flags = 31), "\u001b[13u")
    assertEquals(
      encode(0x01000441, Ctrl, 7, plain = 1089, base = 'c'),
      "\u001b[1089::99;5u",
    )
    assertEquals(KittyKeys.commit("中\u001b😀", 31), "\u001b[0;;20013:128512u")
    assertEquals(KittyKeys.commit("中文", 3), "中文")
    val s = new Screen(10, 3, 0)
    s.write("\u001b[>31u\u001b[?2004h")
    s.reports.text("中文", paste = true)
    assertEquals(s.drain(), "\u001b[200~中文\u001b[201~")
  }
}
