package termi.testing

import Processes.*

final class Seat private (device: Process) {
  private val reader = device.inputReader()
  private val writer = device.outputWriter()

  private def reply(): String = {
    await("input device response", intervalMs = 1)(
      reader.ready() || !device.isAlive
    )
    reader.readLine()
  }
  require(reply() == "ready", "Virtual input device failed to start")

  private def send(command: String): String = {
    writer.write(command + "\n")
    writer.flush()
    reply()
  }

  private def event(op: String, values: Int*): Unit = {
    val time = (System.nanoTime() / 1000000) & 0xffffffffL
    require(send(s"$op $time ${values.mkString(" ")}") == "ok", op)
  }

  // Sway's IPC cursor warp skips motion events while a button is held.
  def move(x: Int, y: Int): Unit = event("m", x, y, Sway.width, Sway.height)
  def press(): Unit = event("b", 1)
  def release(): Unit = event("b", 0)
  def click(): Unit = {
    press()
    release()
  }
  def wheel(delta: Int): Unit = event("w", delta)

  def control(shift: Boolean = false)(body: => Unit): Unit = {
    event("mods", if (shift) 5 else 4)
    try body
    finally event("mods", 0)
  }

  def ime(operation: String, active: Boolean): Unit =
    assert(
      send(operation) == (if (active) "active" else "inactive"),
      s"Unexpected text-input state for $operation",
    )
}

object Seat {
  def withDevice[A](sway: Sway)(body: Seat => A): A =
    using(sway.start(seat.toString)) { process =>
      val device = new Seat(process)
      try body(device)
      finally process.getOutputStream.close()
    }
}
