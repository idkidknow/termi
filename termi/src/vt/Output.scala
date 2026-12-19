package termi.vt

import java.nio.charset.StandardCharsets.UTF_8

/** Keystrokes, paste and replies share one ordered queue across partial PTY
 *  writes.
 */
final class Output {
  private val capacity = 16 * 1024 * 1024
  private var bytes = new Array[Byte](1024)
  private var start = 0
  private var end = 0

  def send(text: String): Unit = send(text.getBytes(UTF_8))

  private[vt] def send(chunk: Array[Byte]): Unit = {
    val pending = end - start
    if (chunk.length > capacity - pending) return
    if (end + chunk.length > bytes.length) {
      val target =
        if (pending + chunk.length <= bytes.length) bytes
        else
          new Array[Byte](
            (bytes.length * 2).max(pending + chunk.length).min(capacity)
          )
      Array.copy(bytes, start, target, 0, pending)
      bytes = target
      start = 0
      end = pending
    }
    Array.copy(chunk, 0, bytes, end, chunk.length)
    end += chunk.length
  }

  /** A zero write leaves the suffix queued and returns false. A negative write
   *  discards it.
   */
  def flush(write: (Array[Byte], Int, Int) => Int): Boolean = {
    while (start < end) {
      val n = write(bytes, start, end - start)
      if (n == 0) return false
      if (n < 0) start = end else start += n
    }
    start = 0
    end = 0
    true
  }
}
