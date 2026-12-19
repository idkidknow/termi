package termi.vt

/** Rows own their OSC 133 boundaries. Commands must never retain rows or
 *  previous commands.
 */
private[vt] object ShellIntegration {
  enum Kind {
    case Prompt, Input, Output, End
  }

  final class Command {
    var phase = Kind.Prompt
    var directory = Option.empty[WorkingDirectory]
    var exitCode = Option.empty[Int]
    var cancelled = false
    var clipped = false
  }

  final case class Mark(col: Int, kind: Kind, command: Command) {
    // Clearing the next prompt at column zero must preserve the preceding exclusive end.
    def cell: Int = if (kind == Kind.End) col - 1 else col
    def inside(from: Int, until: Int): Boolean = cell >= from && cell < until
    def anchored(at: Int): Boolean = col == at && kind == command.phase
  }

  private def field(body: String, key: String): Option[String] = {
    val index = body.indexOf(key)
    if (index < 0) None
    else {
      val start = index + key.length
      val end = body.indexOf(';', start)
      Some(if (end < 0) body.substring(start) else body.substring(start, end))
    }
  }

  private def exitCode(body: String): Option[Int] = {
    if (body.length < 3) return None
    var code = 0
    var i = 2
    while (i < body.length && body(i) != ';') {
      val digit = body(i) - '0'
      if (digit < 0 || digit > 9) return None
      code = code * 10 + digit
      if (code > 255) return None
      i += 1
    }
    Option.when(i > 2)(code)
  }
}

/** Columns use the original row width. The end column is exclusive. */
private[termi] final case class CommandOutput(
    firstRow: Long,
    firstCol: Int,
    lastRow: Long,
    endCol: Int,
) {
  def text(page: Page): String =
    page.text(firstRow, firstCol, lastRow, endCol)

  def contains(row: Long, col: Int): Boolean =
    (row > firstRow || (row == firstRow && col >= firstCol)) &&
      (row < lastRow || (row == lastRow && col < endCol))
}

private[termi] final class ShellIntegration private[vt] (page: Page) {
  import ShellIntegration.*
  import Kind.*

  private var active = Option.empty[Command]
  private var lastCompleted = Option.empty[Command]
  private var owner = Option.empty[String]
  private def phase: Kind = active.fold(End)(_.phase)
  private var seen = false
  private var cwd = Option.empty[WorkingDirectory]
  private var lastUri = ""
  private lazy val budget = new RetainedBytes[WorkingDirectory](4 * 1024 * 1024)
  private var savedDirectory = Option.empty[WorkingDirectory]

  def directory: Option[WorkingDirectory] = cwd
  def hasMarks: Boolean = seen

  private[vt] def reset(): Unit = {
    active = None
    lastCompleted = None
    owner = None
    seen = false
    cwd = None
    lastUri = ""
    savedDirectory = None
  }

  private[vt] def report(uri: String): Unit = {
    if (uri == lastUri && savedDirectory.isDefined) return
    WorkingDirectory.parse(uri).foreach { next =>
      lastUri = uri
      if (!cwd.contains(next) || savedDirectory.isEmpty) {
        cwd = Some(next)
        savedDirectory =
          budget.keep(128 + 2 * (next.host.length + next.path.length))(next)
      }
    }
  }

  private def place(command: Command, kind: Kind): Unit = {
    val col = if (page.wrapPending) page.x + 1 else page.x
    page.current.mark(Mark(col, kind, command))
    command.phase = kind
    seen = true
  }

  private def begin(id: Option[String]): Command = {
    active.foreach(_.phase = End)
    val command = new Command
    active = Some(command)
    owner = id
    command
  }

  private def finish(code: Option[Int]): Unit = {
    active.foreach { command =>
      if (command.phase == Output) {
        command.exitCode = code
        place(command, End)
        lastCompleted = active
      } else {
        command.cancelled = true
        command.phase = End
      }
    }
    active = None
    owner = None
  }

  private[vt] def receive(body: String, freshLine: => Unit): Unit = {
    if (body.isEmpty || (body.length > 1 && body(1) != ';')) return
    val id = field(body, ";aid=").filter(_.nonEmpty)
    val matching = owner.isEmpty || id.isEmpty || id == owner
    body.head match {
      case 'L' => freshLine
      case 'A' | 'N' | 'P' =>
        if (field(body, ";k=").forall(_ == "i")) {
          if (phase == Output) finish(None)
          if (body.head == 'N') freshLine
          place(begin(id), Prompt)
        }
      case 'B' | 'I' if matching && phase == Prompt =>
        if (owner.isEmpty) owner = id
        active.foreach(place(_, Input))
      case 'C' if matching && phase != Output =>
        val command = active.getOrElse(begin(id))
        if (owner.isEmpty) owner = id
        command.directory = savedDirectory
        place(command, Output)
      case 'D' if matching && (phase == Input || phase == Output) =>
        finish(exitCode(body))
      case _ => ()
    }
  }

  /** Search from the viewport's top, clamping forward jumps to the live screen.
   */
  def promptDelta(forward: Boolean, failed: Boolean = false): Int = {
    val top = page.top
    val step = if (forward) 1 else -1
    var row = top + step
    while (row >= page.first && row < page.live) {
      if (
        page
          .line(row)
          .marks
          .exists(m =>
            m.kind == Prompt && !m.command.cancelled &&
              (!failed || m.command.exitCode.exists(_ != 0))
          )
      ) return (top - row).toInt
      row += step
    }
    if (forward) (top - page.live).toInt else 0
  }

  private def output(row: Long, end: Mark): Option[CommandOutput] = {
    val last = if (end.col == 0) row - 1 else row
    if (last < page.first) return None
    val until = if (end.col == 0) page.line(last).columns else end.col
    var first = row
    while (first >= page.first) {
      val marks = page.line(first).marks
      marks.find(m => m.kind == Output && (m.command eq end.command)) match {
        case Some(start) =>
          return Option.when(
            first < last || (first == last && start.col < until)
          )(
            CommandOutput(first, start.col, last, until)
          )
        case None => ()
      }
      first -= 1
    }
    // Only history eviction can leave a valid command without a start boundary.
    Option.when(end.command.clipped)(CommandOutput(page.first, 0, last, until))
  }

  def lastOutput: Option[CommandOutput] = lastCompleted.flatMap(completedOutput)

  private def completedOutput(command: Command): Option[CommandOutput] = {
    // Cursor addressing can put the newest command above an older one.
    var row = page.end - 1
    while (row >= page.first) {
      page
        .line(row)
        .marks
        .find(m => m.kind == End && (m.command eq command)) match {
        case Some(mark) => return output(row, mark)
        case None => ()
      }
      row -= 1
    }
    None
  }

  def outputAt(row: Long, col: Int): Option[CommandOutput] = {
    if (
      lastCompleted.isEmpty || !page
        .contains(row) || col < 0 || col >= page.line(row).columns
    )
      return None
    var next = row
    while (next < page.end) {
      val marks = page.line(next).marks
      if (marks.nonEmpty) {
        val ends =
          marks.filter(m => m.kind == End && (next > row || m.col > col))
        ends.minByOption(_.col) match {
          case Some(end) =>
            return output(next, end).filter(_.contains(row, col))
          case None => ()
        }
      }
      next += 1
    }
    None
  }
}
