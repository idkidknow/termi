package termi.graphics

import termi.Grid
import termi.vt.{Screen, VtSuite}

class CursorMotionSuite extends VtSuite {
  private val grid = Grid(208, 128, 10, 20, 4, 4, 120)
  private val start = CursorRect(4, 4, 10, 20)
  private class Frame {
    val screen = new Screen(grid.cols, grid.rows, 20)
    val motion = new CursorMotion
    def apply(
        ms: Int,
        text: String = "",
        duration: Int = 60,
        cursorOn: Boolean = true,
        layout: Grid = grid,
    ): Option[CursorRect] = {
      screen.write(text)
      motion.step(screen.display, layout, duration, ms * 1000000L, cursorOn)
    }
  }

  test(
    "a single cell slides without delaying VT replies or extending the deadline on repaint"
  ) {
    val frame = new Frame
    assertEquals(frame(0), None)
    assertEquals(frame(10, "a\u001b[6n"), Some(start))
    assertEquals(frame.screen.drain(), "\u001b[1;2R")
    assertEquals(
      frame(40, "\u001b]12;red\u0007", 1000),
      Some(start.copy(x = 12)),
    )
    assert(frame.motion.active)
    assertEquals(frame(70), None)
    assert(!frame.motion.active)
    assertEquals(frame(80, "\u001b[9G"), Some(start.copy(x = 14)))
    assertEquals(frame(500), None)
    assert(!frame.motion.active)
  }

  test(
    "diagonal motion reverses at its sampled position without replaying queued targets"
  ) {
    val frame = new Frame
    frame(0)
    assertEquals(frame(1, "\u001b[3;7H\u001b[5;17H"), Some(start))
    assertEquals(frame(31, "\u001b[H"), Some(start.copy(x = 124, y = 64)))
    assertEquals(frame(61), Some(start.copy(x = 34, y = 19)))
    assertEquals(frame(91), None)
  }

  test(
    "wide tails share a target, the old width persists in flight and clips at the right edge"
  ) {
    val frame = new Frame
    frame(0, "中\u001b[H")
    assertEquals(frame(1, "\u001b[2G"), None)
    assertEquals(frame(2, "\u001b[20G"), Some(start.copy(width = 20)))
    assertEquals(frame(32), Some(start.copy(x = 147, width = 20)))
    assertEquals(frame(61), Some(start.copy(x = 194)))
    assertEquals(frame(62), None)
    assertEquals(frame(63, "\u001b[2G"), Some(start.copy(x = 194)))
    assertEquals(frame(93), Some(start.copy(x = 52)))
    assertEquals(frame(123), None)
    assertEquals(frame(124, "\u001b[4 q"), None)
    assertEquals(frame(125, "\u001b[8G"), Some(start.copy(width = 20)))
    assertEquals(frame(155, "\u001b[6 q"), Some(start.copy(x = 57, width = 20)))
    assertEquals(frame(185), None)
  }

  test("wrap, CR, CRLF, scrolling, screen and style changes all animate") {
    for (
      event <- Seq(
        "x",
        "\r",
        "\r\n",
        "\u001b[2;5r\u001b[S\u001b[4;5H",
        "\u001b[?1049h\u001b[H",
        "\u001b[4 q\u001b[H",
      )
    ) {
      val frame = new Frame
      frame(0, "a" * grid.cols)
      assertEquals(frame(1, event), Some(start.copy(x = 194)), event)
      val mid = frame(31).get
      assert(mid.x > start.x && mid.x < 194, event)
      assertEquals(frame(61), None, event)
      assert(!frame.motion.active)
    }
  }

  test("hidden and blinking cursors resume from the last visible frame") {
    val frame = new Frame
    frame(0)
    frame(1, "abcd")
    val mid = Some(start.copy(x = 34))
    assertEquals(frame(31), mid)
    assertEquals(frame(50, "\u001b[?25l"), None)
    assert(!frame.motion.active)
    assertEquals(frame(100, "abc"), None)
    assertEquals(frame(200, "\u001b[?25h"), mid)
    assertEquals(frame(260), None)
    assertEquals(frame(300, "\r", cursorOn = false), None)
    assertEquals(frame(400), Some(start.copy(x = 74)))
    frame.motion.reset()
    assertEquals(frame(401, "abc"), None)
  }

  test("scrollback preserves the last position and resizing retargets motion") {
    val frame = new Frame
    frame(0, "a\r\n" * grid.rows)
    assert(frame.screen.page.scroll(1))
    assertEquals(frame(2, "abcd"), None)
    assert(frame.screen.page.scroll(-1))
    assertEquals(frame(3), Some(start.copy(y = 104)))
    val scaled = Grid(416, 256, 20, 40, 8, 8, 240)
    assertEquals(frame(33, layout = scaled), Some(CursorRect(34, 104, 20, 40)))
    assertEquals(frame(63, layout = scaled), Some(CursorRect(75, 182, 20, 40)))
    assertEquals(frame(93, layout = scaled), None)
  }

  test("synchronized output animates the new target on release or timeout") {
    val frame = new Frame
    frame(0)
    frame(1, "abcd\u001b[?12h")
    val hold = "\u001b[?2026h"
    val release = "\u001b[?2026l"
    assertEquals(
      frame(31, hold + "\u001b[?1049h\u001b[?25l\r\n"),
      Some(start.copy(x = 34)),
    )
    assert(frame.screen.displayBlinking)
    assertEquals(frame(61, release + "\u001b[?25h"), Some(start.copy(x = 44)))
    assertEquals(frame(121, hold + "\u001b[2;7H"), None)
    assert(frame.screen.expireSync(frame.screen.syncDeadline))
    assertEquals(frame(122), Some(start.copy(y = 24)))
  }
}
