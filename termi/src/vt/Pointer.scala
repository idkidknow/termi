package termi.vt

private[termi] enum PointerShape(val name: String) {
  case Default extends PointerShape("default")
  case ContextMenu extends PointerShape("context-menu")
  case Help extends PointerShape("help")
  case Pointer extends PointerShape("pointer")
  case Progress extends PointerShape("progress")
  case Wait extends PointerShape("wait")
  case Cell extends PointerShape("cell")
  case Crosshair extends PointerShape("crosshair")
  case Text extends PointerShape("text")
  case VerticalText extends PointerShape("vertical-text")
  case Alias extends PointerShape("alias")
  case Copy extends PointerShape("copy")
  case Move extends PointerShape("move")
  case NoDrop extends PointerShape("no-drop")
  case NotAllowed extends PointerShape("not-allowed")
  case Grab extends PointerShape("grab")
  case Grabbing extends PointerShape("grabbing")
  case EResize extends PointerShape("e-resize")
  case NResize extends PointerShape("n-resize")
  case NeResize extends PointerShape("ne-resize")
  case NwResize extends PointerShape("nw-resize")
  case SResize extends PointerShape("s-resize")
  case SeResize extends PointerShape("se-resize")
  case SwResize extends PointerShape("sw-resize")
  case WResize extends PointerShape("w-resize")
  case EwResize extends PointerShape("ew-resize")
  case NsResize extends PointerShape("ns-resize")
  case NeswResize extends PointerShape("nesw-resize")
  case NwseResize extends PointerShape("nwse-resize")
  case ColResize extends PointerShape("col-resize")
  case RowResize extends PointerShape("row-resize")
  case AllScroll extends PointerShape("all-scroll")
  case ZoomIn extends PointerShape("zoom-in")
  case ZoomOut extends PointerShape("zoom-out")
}

private[termi] object PointerShape {
  lazy val byName = values.iterator.map(p => p.name -> p).toMap
}

// Unknown pointer names must never reach the compositor or be echoed to the PTY.
private[termi] final class PointerStack {
  private var stack = List.empty[PointerShape]
  def current: Option[PointerShape] = stack.headOption
  def reset(): Unit = stack = Nil

  private def query(name: String): String = name match {
    case "__current__" => current.fold("0")(_.name)
    case "__default__" | "__grabbed__" => "text"
    case _ => if (PointerShape.byName.contains(name)) "1" else "0"
  }

  def update(body: String, output: Output): Unit = body.headOption match {
    case Some('?') =>
      val answer = body.tail.split(",", -1).iterator.map(query).mkString(",")
      output.send("\u001b]22;" + answer + "\u001b\\")
    case Some('>') =>
      body.tail.split(',').iterator.flatMap(PointerShape.byName.get).foreach {
        p =>
          stack = p :: stack.take(15)
      }
    case Some('<') => stack = stack.drop(1)
    case _ =>
      val name = body.stripPrefix("=")
      if (name.isEmpty) reset()
      else
        PointerShape.byName.get(name).foreach(p => stack = p :: stack.drop(1))
  }
}
