package termi.vt

import java.nio.charset.StandardCharsets.UTF_8

final case class WebUrl private (value: String)

object WebUrl {
  val maxBytes = 8192

  private def spaceOrControl(cp: Int): Boolean =
    Character.isWhitespace(cp) || Character.isSpaceChar(cp) ||
      Character.isISOControl(cp) || Character.getType(cp) == Character.FORMAT

  private def validPort(suffix: String): Boolean =
    suffix.isEmpty ||
      (suffix.startsWith(":") && suffix.length > 1 &&
        suffix.tail.forall(c => c >= '0' && c <= '9') && suffix.tail.toIntOption
          .exists(_ <= 65535))

  private def validAuthority(text: String): Boolean = {
    if (text.startsWith("[")) {
      val end = text.indexOf(']')
      if (end < 2) return false
      val address = text.substring(1, end)
      address.contains(':') && address.forall(c =>
        c == ':' || c == '.' ||
          "0123456789abcdefABCDEF".contains(c)
      ) && validPort(text.substring(end + 1))
    } else {
      val (host, port) = text.span(_ != ':')
      host.nonEmpty && !host.startsWith(".") &&
      host.forall(c => c >= 128 || c.isLetterOrDigit || "-._".contains(c)) &&
      validPort(port)
    }
  }

  def parse(text: String): Option[WebUrl] = {
    val start =
      if (text.regionMatches(true, 0, "https://", 0, 8)) 8
      else if (text.regionMatches(true, 0, "http://", 0, 7)) 7
      else return None
    if (text.length > maxBytes || text.getBytes(UTF_8).length > maxBytes)
      return None
    var i = start
    while (i < text.length) {
      val cp = text.codePointAt(i)
      if (spaceOrControl(cp) || (cp < 128 && "\\<>\"".contains(cp.toChar)))
        return None
      i += Character.charCount(cp)
    }
    val authority = text.substring(start).takeWhile(c => !"/?#".contains(c))
    Option.when(validAuthority(authority))(WebUrl(text))
  }

  private[vt] def separator(cell: Cell): Boolean = {
    val cp = cell.code
    cell.blank || cell.style.conceal || spaceOrControl(cp) ||
    (cp <= 0xffff && "<>\"'|`\\、。〈〉《》「」『』【】‘’“”！，：；？（）".contains(cp.toChar))
  }
}

/** OSC 8 spans without an id stay distinct even when their targets match. */
final class Link(val url: WebUrl, val id: Option[String]) {
  def sameGroup(other: Link): Boolean =
    (this eq other) || (id.nonEmpty && id == other.id && url == other.url)
}

private[vt] final class LinkBudget(limit: Int = 16 * 1024 * 1024) {
  private val budget = new RetainedBytes[Link](limit)

  def create(url: WebUrl, id: Option[String]): Option[Link] = {
    val bytes = 128 + 2 * (url.value.length + id.fold(0)(_.length))
    budget.keep(bytes)(new Link(url, id))
  }
}

sealed trait Hover {
  def url: WebUrl
  def row: Int
  def preview: Boolean
  def covers(index: Int, cell: Cell): Boolean
}

object Hover {
  private final case class Label(link: Link, row: Int) extends Hover {
    def url: WebUrl = link.url
    def preview: Boolean = true
    def covers(index: Int, cell: Cell): Boolean =
      cell.link.exists(link.sameGroup)
  }

  private final case class Plain(
      url: WebUrl,
      row: Int,
      start: Int,
      end: Int,
      preview: Boolean,
  ) extends Hover {
    def covers(index: Int, cell: Cell): Boolean = index >= start && index < end
  }

  def at(page: Page, index: Int): Option[Hover] = {
    if (index < 0 || index >= page.rows * page.cols) return None
    val row = index / page.cols
    val point = Position(page.top + row, index % page.cols).lead(page)
    val cell = point.cell(page)
    if (cell.blank || cell.style.conceal) None
    else
      cell.link match {
        case Some(link) => Some(Label(link, row))
        case None => detect(page, point, row)
      }
  }

  // The last column before a wide-character wrap can be padding.
  private final case class Position(row: Long, col: Int) {
    def cell(page: Page): Cell = page.line(row)(col)
    def lead(page: Page): Position =
      if (col > 0 && cell(page).trailing) copy(col = col - 1) else this
    def index(page: Page): Int =
      (row - page.top).toInt * page.cols + col.min(page.cols)

    def previous(page: Page): Option[Position] = {
      if (col > 0) Some(copy(col = col - 1).lead(page))
      else if (row > page.first && page.line(row).continued)
        Some(Position(row - 1, page.line(row - 1).logicalEnd - 1).lead(page))
      else None
    }
    def next(page: Page): Option[Position] = {
      val x = col + cell(page).width.max(1)
      if (x < page.line(row).logicalEnd) Some(copy(col = x))
      else if (row + 1 < page.end && page.line(row + 1).continued)
        Some(Position(row + 1, 0))
      else None
    }
  }

  private def scheme(page: Page, point: Position): Boolean = {
    val word = point.previous(page).exists { before =>
      val c = before.cell(page).code
      c < 128 && (Character.isLetterOrDigit(c) || c == '_')
    }
    if (word) return false
    var p = Option(point)
    var i = 0
    val prefix = "https://"
    while (i < prefix.length && p.isDefined) {
      val cp = p.get.cell(page).code
      if (i == 4 && cp == ':') i += 1
      if (cp > 127 || Character.toLowerCase(cp) != prefix(i)) return false
      p = p.get.next(page)
      i += 1
    }
    i == prefix.length
  }

  private def detect(page: Page, point: Position, row: Int): Option[Hover] = {
    var p = Option(point)
    var start = Option.empty[Position]
    var budget = WebUrl.maxBytes
    while (budget > 0 && p.exists(pos => !WebUrl.separator(pos.cell(page)))) {
      val at = p.get
      val cp = at.cell(page).code
      if ((cp == 'h' || cp == 'H') && scheme(page, at)) start = p
      p = at.previous(page)
      budget -= 1
    }
    start.flatMap(from => scan(page, point, row, from))
  }

  private def scan(
      page: Page,
      point: Position,
      row: Int,
      start: Position,
  ): Option[Hover] = {
    val text = new java.lang.StringBuilder
    val nesting = Array(0, 0, 0)
    val delimiters = "()[]{}"
    var p = Option(start)
    var end = start
    var keep = 0
    var clipped = start.row < page.top
    var stop = false
    while (!stop && p.nonEmpty) {
      val at = p.get
      val c = at.cell(page)
      val ch = c.code
      if (WebUrl.separator(c)) stop = true
      else {
        val bracket = delimiters.indexOf(ch)
        if (bracket >= 0) {
          val which = bracket / 2
          if (bracket % 2 == 0) nesting(which) += 1
          else if (nesting(which) == 0) stop = true
          else nesting(which) -= 1
        }
        if (!stop) {
          c.appendTo(text)
          if (text.length > WebUrl.maxBytes) return None
          if (".,;:!?".indexOf(ch) < 0) {
            keep = text.length
            end = at.copy(col = at.col + c.width)
            if (end.col > page.cols || end.row >= page.top + page.rows)
              clipped = true
          }
          p = at.next(page)
        }
      }
    }
    if (end.row < point.row || (end.row == point.row && end.col <= point.col))
      None
    else
      WebUrl
        .parse(text.substring(0, keep))
        .map(url =>
          Plain(url, row, start.index(page), end.index(page), clipped)
        )
  }
}
