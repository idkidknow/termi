package termi.input

import cats.effect.IO
import termi.{Terminal, Window}
import wayland4s.protocols.cats.client.wp.text_input.v3.*

final class Ime(win: Window, term: Terminal) {
  private var enabled = false
  private var pending = ""
  private var commit = ""
  private var rectangle = Option.empty[(Int, Int, Int, Int)]
  val events = ZwpTextInputV3.events[IO].collect {
    case (device, ZwpTextInputV3.Event.Enter(_)) =>
      IO {
        enabled = true
        rectangle = None
      } *> device.enable *>
        device.setContentType(
          ZwpTextInputV3.ContentHint.None,
          ZwpTextInputV3.ContentPurpose.Terminal,
        ) *>
        device.commit
    case (_, ZwpTextInputV3.Event.Leave(_)) =>
      IO {
        enabled = false
        pending = ""
        commit = ""
        term.preedit = ""
        term.dirty = true
      }
    case (_, ZwpTextInputV3.Event.PreeditString(text, _, _)) =>
      IO { pending = text.getOrElse("") }
    case (_, ZwpTextInputV3.Event.CommitString(text)) =>
      IO { commit = text.getOrElse("") }
    case (_, ZwpTextInputV3.Event.Done(_)) if enabled =>
      IO {
        term.text(KittyKeys.commit(commit, term.screen.page.keyboard.flags))
        term.preedit = pending
        commit = ""
        pending = ""
        term.dirty = true
      }
  }

  def position: IO[Unit] = IO.defer {
    win.textInput match {
      case Some(device) if enabled =>
        val page = term.screen.page
        val g = term.grid
        val rect = (
          win.logical(g.padX + page.x * g.cw),
          win.logical(g.padY + page.y * g.ch),
          win.logical(g.cw),
          win.logical(g.ch),
        )
        if (rectangle.contains(rect)) IO.unit
        else {
          rectangle = Some(rect)
          device.setCursorRectangle(
            rect._1,
            rect._2,
            rect._3,
            rect._4,
          ) *> device.commit
        }
      case _ => IO.unit
    }
  }
}
