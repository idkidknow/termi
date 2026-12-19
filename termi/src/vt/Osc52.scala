package termi.vt

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.util.Base64

private[vt] object Osc52 {
  val maxBytes = 1024 * 1024
  private val maxEncoded = (maxBytes + 2) / 3 * 4

  def header(s: java.lang.StringBuilder): Boolean =
    s.length >= 3 && s.charAt(0) == '5' &&
      s.charAt(1) == '2' && s.charAt(2) == ';'

  def accepts(targets: String): Boolean =
    targets.isEmpty || (targets.contains('c') &&
      targets.forall(c => "cpqs01234567".contains(c)))
}

/** A large copy must not inflate the persistent OSC buffer. */
private[vt] final class Osc52 {
  private val encoded = new ByteArrayOutputStream

  def append(cp: Int): Boolean = {
    if (
      cp == '?' || cp < 0x21 || cp > 0x7e || encoded.size() >= Osc52.maxEncoded
    )
      false
    else {
      encoded.write(cp)
      true
    }
  }

  def finish(): Option[Array[Byte]] =
    if (encoded.size() == 0) None
    else
      try {
        val bytes = Base64.getDecoder.decode(encoded.toByteArray)
        if (bytes.length > Osc52.maxBytes || bytes.contains(0.toByte)) None
        else {
          StandardCharsets.UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes))
          Some(bytes)
        }
      } catch {
        case _: IllegalArgumentException | _: CharacterCodingException => None
      }
}
