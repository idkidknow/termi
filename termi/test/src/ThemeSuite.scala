package termi.vt

import termi.config.Options

class ThemeSuite extends VtSuite {
  private val osc = "\u001b]"
  private val st = "\u001b\\"
  private val csi = "\u001b["
  private def request(s: Screen, payload: String): Unit =
    s.split(osc + payload + st)

  test(
    "OSC colors accept variable channel widths, intensities and X color names"
  ) {
    for (
      (spec, expected) <- List(
        "#aB3" -> 0xaabb33,
        "#0123aB" -> 0x0123ab,
        "#FFF000888" -> 0xff0088,
        "#aaaaBBBB3333" -> 0xaabb33,
        "rgb:a/Bb/333" -> 0xaabb33,
        "rgb:1000/0/ffff" -> 0x1000ff,
        "rgbi:0.5/1/0.0" -> 0x80ff00,
        "navy blue" -> 0x000080,
        "NavyBlue" -> 0x000080,
        "RED" -> 0xff0000,
        "gray100" -> 0xffffff,
      )
    ) assertEquals(ColorSpec.parse(spec), Some(expected), spec)
    for (
      invalid <- List(
        "",
        "#",
        "#0000",
        "#12x",
        "#123456789012345",
        "rgb:",
        "rgb:/1/f",
        "rgb:1/ff/0/1",
        "rgb:1/ff/abcde",
        "rgb:+1/2/3",
        "rgbi:./0/1",
        "rgbi:1.01/0/0",
        "rgbi:0/0/NaN",
        "rgbi:0/-1/0",
        "rgbi:0/0/0.1.2",
        "unknown name",
        "red ",
        "gray101",
        "0" * 1024,
      )
    )
      assertEquals(ColorSpec.parse(invalid), None, invalid)
  }

  test(
    "palette pairs are applied in order and both selective and full resets work"
  ) {
    val s = new Screen(12, 3, 4)
    val base = s.palette
    request(s, "4;1;#123;1;?;2;red;255;rgb:f/f/f;1;#fed;1;?;99")
    assertEquals(
      s.drain(),
      osc + "4;1;rgb:1111/2222/3333" + st +
        osc + "4;1;rgb:ffff/eeee/dddd" + st,
    )
    assertEquals(s.palette(1), 0xffeedd)
    assertEquals(s.palette(2), 0xff0000)
    assertEquals(s.palette(255), 0xffffff)
    request(s, "104;1;bogus;256;255;255;-1")
    assertEquals(s.palette(1), base(1))
    assertEquals(s.palette(255), base(255))
    assertEquals(s.palette(2), 0xff0000)
    request(s, "104")
    assert(s.palette.sameElements(base))
    request(s, "4;0;red;1;yellow")
    request(s, "104;")
    assert(s.palette.sameElements(base))
  }

  test(
    "invalid, overlong and cancelled OSC payloads cannot corrupt the palette"
  ) {
    val s = new Screen(12, 3, 4)
    val old = s.display.colors
    request(s, "4;;red;+1;green;256;?;999999999999;blue;1;#abcde;2;#ffff")
    request(s, "10;invalid;rgb:5/1;#rr00gg")
    s.split(osc + "4;2;red\u0018" + osc + "11;#fff\u001a")
    s.write(osc + "4;1;#fff;2;" + ("f" * 65536) + st + "OK")
    assert(old.sameAs(s.display.colors))
    assertEquals(s.drain(), "")
    assertEquals(s.cell(0).code, 'O'.toInt)
    request(s, "10;;white;green")
    assertEquals(s.display.colors.foreground, old.foreground)
    assertEquals(s.display.colors.background, 0xffffff)
    assertEquals(s.display.colors.cursor, 0x00ff00)
  }

  test(
    "overrides survive configuration changes and reset to the latest defaults"
  ) {
    val s = new Screen(12, 3, 4)
    val options = Options.defaults
    val palette = options.colors.palette.clone()
    palette(1) = 0xabcdef
    palette(2) = 0x123456
    val next = options.colors.copy(
      foreground = 0x111111,
      background = 0xffffff,
      cursor = 0x333333,
      palette = palette,
    )
    s.write(csi + "?2031h")
    request(s, "4;1;#010203")
    request(s, "10;#aba;#ffc;#efe")
    s.write(csi + "?996n")
    assertEquals(s.drain(), csi + "?997;1n")
    assertEquals(s.display.colors.cursorText, 0xffffcc)
    s.configure(options.copy(colors = next), true)
    assertEquals(s.drain(), csi + "?997;2n")
    assertEquals(s.palette(1), 0x010203)
    assertEquals(s.palette(2), 0x123456)
    assertEquals(s.display.colors.foreground, 0xaabbaa)
    assertEquals(s.display.colors.background, 0xffffcc)
    assertEquals(s.display.colors.cursor, 0xeeffee)
    request(s, "111")
    assertEquals(s.display.colors.background, next.background)
    assertEquals(s.display.colors.cursor, 0xeeffee)
    request(s, "112;")
    request(s, "110")
    request(s, "104;1")
    assertEquals(s.display.colors.foreground, next.foreground)
    assertEquals(s.display.colors.cursor, next.cursor)
    assertEquals(s.palette(1), 0xabcdef)
    assertEquals(s.drain(), "")
    s.configure(
      options.copy(colors = next.copy(cursorTextOverride = Some(0x654321))),
      true,
    )
    request(s, "11;#222")
    assertEquals(s.display.colors.cursorText, 0x654321)
    assertEquals(s.drain(), "")
  }

  test("synchronized views freeze colors while OSC reads the live state") {
    val s = new Screen(12, 3, 4)
    val old = s.display.colors
    s.write(csi + "?2026h")
    request(s, "4;1;#555;1;?")
    request(s, "11;#333")
    request(s, "11;?")
    assertEquals(
      s.drain(),
      osc + "4;1;rgb:5555/5555/5555" + st + osc + "11;rgb:3333/3333/3333" + st,
    )
    assertEquals(s.display.colors.background, old.background)
    assertEquals(s.display.colors.palette(1), 0xe86b71)
    s.write(csi + "?2026l")
    assertEquals(s.display.colors.palette(1), 0x555555)
    assertEquals(s.display.colors.background, 0x333333)
    s.write(csi + "?1049h" + csi + "!p")
    assertEquals(s.display.colors.palette(1), 0x555555)
    assertEquals(s.display.colors.background, 0x333333)
    s.write("\u001bc")
    assert(old.sameAs(s.display.colors))
  }
}
