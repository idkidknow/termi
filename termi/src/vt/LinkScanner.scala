package termi.vt

/** Half-open UTF-16 offsets in one logical line, independent of mouse position.
 */
private[vt] object LinkScanner {
  final case class Span(start: Int, end: Int, uri: LinkUri)

  private val brackets = "()[]{}"
  private val punctuation = ".,;:!?"
  private val quotes = "<>\"'|`\\、。〈〉《》「」『』【】‘’“”！，：；？（）"
  private[vt] val maxDepth = 32

  def separator(cp: Int): Boolean =
    LinkUri.spaceOrControl(cp) || quotes.indexOf(cp) >= 0

  private def prefixLength(
      text: String,
      at: Int,
      prefixes: List[String],
  ): Int = {
    if (!LinkUri.schemeStart(text.charAt(at))) return 0
    if (at > 0) {
      val previous = text.charAt(at - 1)
      if (LinkUri.schemeChar(previous) || previous == '_') return 0
    }
    var colon = at + 1
    while (colon < text.length && LinkUri.schemeChar(text.charAt(colon)))
      colon += 1
    if (colon == text.length || text.charAt(colon) != ':') return 0
    val n = colon - at
    var shortest = Int.MaxValue
    prefixes.foreach { prefix =>
      if (
        prefix.length < shortest && prefix.length > n && prefix.charAt(
          n
        ) == ':' &&
        text.regionMatches(true, at, prefix, 0, n) &&
        text.regionMatches(colon, prefix, n, prefix.length - n)
      )
        shortest = prefix.length
    }
    if (shortest == Int.MaxValue) 0 else shortest
  }

  def scan(text: String, prefixes: List[String]): Vector[Span] = {
    if (prefixes.isEmpty) return Vector.empty
    val spans = Vector.newBuilder[Span]
    val stack = new Array[Char](maxDepth)
    var i = 0
    while (i < text.length) {
      val start = i
      val prefix = prefixLength(text, i, prefixes)
      if (prefix == 0) i += 1
      else {
        // A configured prefix owns the whole token, including any nested URI.
        var depth = 0
        var end = start
        var stop = false
        var overflow = false
        while (i < text.length && !stop) {
          val cp = text.codePointAt(i)
          if (separator(cp)) stop = true
          else {
            val bracket = brackets.indexOf(cp)
            if (bracket >= 0 && !overflow) {
              if (bracket % 2 == 0) {
                if (depth == maxDepth) overflow = true
                else {
                  stack(depth) = brackets.charAt(bracket + 1)
                  depth += 1
                }
              } else if (depth == 0 || stack(depth - 1) != cp) stop = true
              else depth -= 1
            }
            if (!stop) {
              i += Character.charCount(cp)
              if (punctuation.indexOf(cp) < 0) end = i
            }
          }
        }
        if (
          !overflow && depth == 0 && end - start >= prefix && end - start <= LinkUri.maxBytes
        )
          LinkUri
            .parse(text.substring(start, end))
            .foreach(uri => spans += Span(start, end, uri))
      }
    }
    spans.result()
  }
}
