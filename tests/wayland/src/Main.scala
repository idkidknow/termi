package termi.testing

import Processes.*

object Main {
  def main(args: Array[String]): Unit = {
    Sway.isolated(testFonts = true) { sway =>
      temporary { work =>
        Seat.withDevice(sway) { device =>
          val session = new Session(sway, work, device)
          val selection = new Selection(sway, work, device)
          val configuration = new Configuration(sway, work, device)
          val protocols = new Protocols(sway, work, device)
          session.smoke()
          session.terminfo()
          configuration.configured(selection)
          configuration.translucent()
          // The hotplug tests above must start without a keyboard.
          sway.persistentKeyboard {
            selection.scroll()
            selection.hyperlinks()
            protocols.mouse()
            protocols.shell()
            configuration.notices()
            configuration.live()
            configuration.animation()
            protocols.colors()
            protocols.clipboard()
            protocols.keyboard()
            session.editor()
            session.interactive()
          }
          session.windowClose()
        }
      }
    }
    Rendering.run()
    Sway.weston()
  }
}
