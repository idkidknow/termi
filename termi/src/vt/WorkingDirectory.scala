package termi.vt

import java.nio.charset.StandardCharsets.UTF_8

/** OSC 7 can report a remote directory. Never resolve it on the local
 *  filesystem.
 */
private[termi] final case class WorkingDirectory(host: String, path: String)

private[vt] object WorkingDirectory {
  private def validHost(host: String): Boolean =
    if (host.length > 255) false
    else if (host.startsWith("[") && host.endsWith("]")) {
      val ip = host.substring(1, host.length - 1)
      ip.contains(':') && ip.forall("0123456789abcdefABCDEF:.".contains(_))
    } else
      host.forall(c => c.isLetterOrDigit || "-._".contains(c))

  // Decode once and preserve literal plus signs in URI paths.
  private def decode(text: String): Option[String] = {
    if (text.exists(c => c == '?' || c == '#')) return None
    if (!text.contains('%')) return Some(text)
    val bytes = text.getBytes(UTF_8)
    var i = 0
    var n = 0
    while (i < bytes.length) {
      if (bytes(i) == '%') {
        if (i + 2 >= bytes.length) return None
        val high = Character.digit(bytes(i + 1).toChar, 16)
        val low = Character.digit(bytes(i + 2).toChar, 16)
        if (high < 0 || low < 0) return None
        bytes(n) = ((high << 4) | low).toByte
        i += 3
      } else {
        bytes(n) = bytes(i)
        i += 1
      }
      n += 1
    }
    Some(new String(bytes, 0, n, UTF_8))
  }

  def parse(uri: String): Option[WorkingDirectory] = {
    val kitty = "kitty-shell-cwd://"
    val raw = uri.startsWith(kitty)
    val start =
      if (raw) kitty.length
      else if (uri.regionMatches(true, 0, "file://", 0, 7)) 7
      else if (uri.regionMatches(true, 0, "file:/", 0, 6)) 5
      else return None
    val slash = uri.indexOf('/', start)
    if (slash < 0 || uri.getBytes(UTF_8).length > 8192) return None
    val host = uri.substring(start, slash)
    if (!validHost(host)) return None
    val path = uri.substring(slash)
    (if (raw) Some(path) else decode(path))
      .filterNot(_.exists(c => c == '\ufffd' || Character.isISOControl(c)))
      .map(WorkingDirectory(host, _))
  }
}
