package termi.vt

import java.nio.charset.StandardCharsets.UTF_8

/** First redraws on an isolated 80×24 PTY with TERM=termi. */
class ReplaySuite extends VtSuite {
  private val first = "replay 中 e\u0301"
  private val second = "second line"
  private val enter = "\u001b[?1049h\u001b[?1h\u001b="
  private val clear = "\u001b[H\u001b[2J"
  private val erase = "\u001b[K"
  private val show = "\u001b[?25h"
  private val hide = "\u001b[?25l"

  private def replay(data: String, bytes: Int, cursor: Int): Screen = {
    assertEquals(data.getBytes(UTF_8).length, bytes)
    val s = new Screen(80, 24, 5000)
    s.resize(80, 24, 10, 22)
    s.split(data)
    assert(s.alternate && s.visible)
    assertEquals(s.page.cursor, cursor)
    assertEquals(s.page.selection(0, 159), first + "\n" + second)
    assertEquals(s.page(0)(7).width, 2)
    assertEquals(s.page(0)(10).combining, Vector(0x301))
    s
  }

  test("Vim 9.2: startup probes, file text and end-of-buffer rows") {
    val filler = "~" + " " * 79
    val data = enter + "\u001b[?2004h\u001b[1;24r\u001b[27m\u001b[24m\u001b[23m\u001b[0m" +
      clear + hide + "\u001b[24;1H\"sample.txt\" 2L, 27B\u001b[2;1H▽\u001b[6n\u001b[2;1H  " +
      "\u001b[3;1H\u001bPzz\u001b\\\u001b[0%m\u001b[6n\u001b[3;1H" + " " * 11 +
      "\u001b[1;1H\u001b[14t\u001b[16t\u001b[1;1H" + first + "\r\n" + second +
      "\u001b[2;12H" + erase + "\u001b[3;1H\u001b[94m" + filler +
      (4 to 23).map(n => s"\u001b[$n;1H$filler").mkString + show + "\u001b[1;1H"
    val s = replay(data, 2044, 0)
    assertEquals(
      s.drain(),
      "\u001b[2;2R\u001b[3;1R\u001b[4;528;800t\u001b[6;22;10t",
    )
    assertEquals(s.page(22)(0).style.fg, Color.Indexed(12))
  }

  test("Emacs 31.1: screen re-entry, echo area, erase and home") {
    val message =
      "\u001b[24d" + hide + "For information about GNU Emacs and the GNU system, type " +
        "\u001b[38;2;173;216;230m\u001b[48;2;48;48;48mC-h C-a\u001b[39;49m." + erase
    val data =
      enter + clear + "\u001b[24d" + erase + "\u001b[?1l\u001b>" + show +
        "\u001b[?1049l\u001b[39;49m\r" + enter + clear + message + show + "\u001b[H\n" +
        clear + message + "\u001b[H" + first + erase + "\r\n" + second + erase +
        "\r\n" + (erase + "\n") * 20 + erase + show + "\u001b[H"
    assertEquals(replay(data, 473, 0).drain(), "")
  }

  test("tmux 3.8: probes, two synchronized frames and combining backspace") {
    val mouseOff = "\u001b[?1006l\u001b[?1000l\u001b[?1002l\u001b[?1003l"
    val start = "\u001b(B\u001b[m" + show + mouseOff + "\u001b[1;1H\u001b[1;24r"
    val frame =
      "\u001b[1;1H" + mouseOff + "\u001b[?1006h\u001b[?1000h\u001b[?1002h" +
        "\u001b[?2026h" + hide + (erase + "\r\n") * 23 + erase + show + "\u001b[H\u001b[?2026l"
    val data = "\u001b[?1049h" + clear + "\u001b[?1h\u001b=" + show +
      "\u001b[?1000l\u001b[?1002l\u001b[?1003l\u001b[?1006l\u001b[?1005l\u001b[?2004h\u001b[?2031h\u001b[?996n" +
      start + "\u001b[c\u001b[>c\u001b[>q\u001b[?2026$p\u001b]10;?\u001b\\\u001b]11;?\u001b\\" +
      frame + "\u001b[18t\u001b[14t" + start + frame + "replay 中 e\be\u0301\r\n" + second + "\r\n"
    val s = replay(data, 704, 160)
    assertEquals(s.syncDeadline, Long.MaxValue)
    assertEquals(s.reports.mouseMode, 1002)
    assertEquals(
      s.drain(),
      s"\u001b[?997;1n\u001b[?1;2c\u001b[>0;1;0c\u001bP>|termi ${termi.Version}\u001b\\" +
        "\u001b[?2026;2$y\u001b]10;rgb:d8d8/dede/e9e9\u001b\\" +
        "\u001b]11;rgb:1515/1919/1f1f\u001b\\\u001b[8;24;80t\u001b[4;528;800t",
    )
  }
}
