package termi.vt

import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.control.NonFatal

final case class LinkUri private (value: String)

object LinkUri {
  val maxBytes = 8192

  private[vt] def spaceOrControl(cp: Int): Boolean =
    Character.isWhitespace(cp) || Character.isSpaceChar(cp) ||
      Character.isISOControl(cp) || Character.getType(cp) == Character.FORMAT

  private[vt] def schemeStart(cp: Int): Boolean =
    (cp >= 'a' && cp <= 'z') || (cp >= 'A' && cp <= 'Z')

  private[vt] def schemeChar(cp: Int): Boolean =
    schemeStart(cp) || (cp >= '0' && cp <= '9') || "+-.".indexOf(cp) >= 0

  private def clean(text: String): Boolean = {
    if (text.length > maxBytes || text.getBytes(UTF_8).length > maxBytes)
      return false
    var i = 0
    while (i < text.length) {
      val cp = text.codePointAt(i)
      if (
        spaceOrControl(cp) || cp == 0xfffd ||
        (cp < 128 && "\\<>\"".contains(cp.toChar))
      ) return false
      i += Character.charCount(cp)
    }
    true
  }

  // A prefix can end just after the scheme or before the host.
  private[termi] def validPrefix(text: String): Boolean = {
    val colon = text.indexOf(':')
    colon > 0 && schemeStart(text.head) && clean(text) &&
    text.take(colon).forall(c => schemeChar(c))
  }

  // URI also accepts registry authorities such as "host:bad-port".
  private def validAuthority(raw: String): Boolean = {
    val at = raw.indexOf('@')
    val colon = raw.lastIndexOf(':')
    at == raw.lastIndexOf('@') &&
    (colon <= at || colon < raw.lastIndexOf(']') || {
      val port = raw.substring(colon + 1)
      port.forall(c => c >= '0' && c <= '9') && port.toIntOption.exists(
        _ <= 65535
      )
    })
  }

  def parse(text: String): Option[LinkUri] = {
    if (text.isEmpty || !clean(text)) return None
    try {
      val uri = new URI(text)
      Option.when(
        uri.isAbsolute && Option(uri.getRawAuthority).forall(validAuthority)
      )(
        LinkUri(text)
      )
    } catch {
      case NonFatal(_) => None
    }
  }

}

/** OSC 8 spans without an id stay distinct even when their targets match. */
final class Link(val uri: LinkUri, val id: Option[String]) {
  def sameGroup(other: Link): Boolean =
    (this eq other) || (id.nonEmpty && id == other.id && uri == other.uri)
}

private[vt] final class LinkBudget(limit: Int = 16 * 1024 * 1024) {
  private val budget = new RetainedBytes[Link](limit)

  def create(uri: LinkUri, id: Option[String]): Option[Link] = {
    val bytes = 128 + 2 * (uri.value.length + id.fold(0)(_.length))
    budget.keep(bytes)(new Link(uri, id))
  }
}

sealed trait Hover {
  def uri: LinkUri
  def row: Int
  def preview: Boolean
  def covers(index: Int, cell: Cell): Boolean
}

object Hover {

  private final case class Label(link: Link, row: Int) extends Hover {
    def uri: LinkUri = link.uri
    def preview: Boolean = true
    def covers(index: Int, cell: Cell): Boolean =
      cell.link.exists(link.sameGroup)
  }

  private[vt] final case class Plain(
      uri: LinkUri,
      row: Int,
      start: Int,
      end: Int,
      preview: Boolean,
  ) extends Hover {
    def covers(index: Int, cell: Cell): Boolean =
      index >= start && index < end && (!cell.blank || cell.trailing)
  }

  // Explicit links are available immediately, even with automatic detection disabled.
  def cell(page: Page, index: Int): Cell = {
    if (index < 0 || index >= page.rows * page.cols) return Cell.empty
    val line = page.visible(index / page.cols)
    val col = index % page.cols
    val c = line(col)
    if (c.trailing) line(col - 1) else c
  }

  def at(page: Page, index: Int, links: LinkIndex): Option[Hover] = {
    val c = cell(page, index)
    if (c.blank || c.style.conceal) None
    else
      c.link match {
        case Some(link) => Some(Label(link, index / page.cols))
        case None => links.at(index, index / page.cols)
      }
  }

  def automatic(page: Page, index: Int): Boolean = {
    val c = cell(page, index)
    !c.blank && !c.style.conceal && c.link.isEmpty && !LinkScanner.separator(
      c.code
    )
  }
}
