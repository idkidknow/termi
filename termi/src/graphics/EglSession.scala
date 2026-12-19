package termi.graphics

import cats.effect.{IO, Resource}
import scala.scalanative.unsafe.*
import termi.bindings.Pixman
import termi.bindings.Egl.*

private[termi] final class EglSession private (
    display: Display,
    config: Config,
    context: Context,
    white: Pixman.Image,
) {
  import EglSession.*

  private var surface = Option.empty[Surface]

  def activate(window: Long): Gpu = {
    val target =
      eglCreatePlatformWindowSurface(display, config, window.toPtr[Byte], null)
    verify(target != null, "eglCreatePlatformWindowSurface")
    surface = Some(target)
    verify(
      eglMakeCurrent(display, target, target, context) != 0,
      "eglMakeCurrent",
    )
    // wl_surface.frame already provides pacing.
    eglSwapInterval(display, 0)
    new Gpu(
      white,
      () => verify(eglSwapBuffers(display, target) != 0, "eglSwapBuffers"),
    )
  }

  private def detach(): Unit = surface.foreach { target =>
    eglMakeCurrent(display, null, null, null)
    eglDestroySurface(display, target)
  }
}

private[termi] object EglSession {
  private val Wayland = 0x31d8
  private val OpenGlEs = 0x30a0
  private val NoneAttr = 0x3038
  private val ClientVersion = 0x3098
  private val SurfaceType = 0x3033
  private val RenderableType = 0x3040
  private val WindowBit = 4
  private val Es2Bit = 4
  private val RedSize = 0x3024
  private val GreenSize = 0x3023
  private val BlueSize = 0x3022
  private val AlphaSize = 0x3021

  private def verify(ok: Boolean, operation: String): Unit =
    if (!ok)
      throw new java.io.IOException(
        f"$operation failed (EGL 0x${eglGetError()}%04x)"
      )

  private def choose(display: Display): Config = {
    verify(eglInitialize(display, null, null) != 0, "eglInitialize")
    verify(eglBindAPI(OpenGlEs) != 0, "eglBindAPI")
    val attrs = Array(
      SurfaceType,
      WindowBit,
      RenderableType,
      Es2Bit,
      RedSize,
      8,
      GreenSize,
      8,
      BlueSize,
      8,
      AlphaSize,
      8,
      NoneAttr,
    )
    val config = stackalloc[Config]()
    val count = stackalloc[Int]()
    verify(
      eglChooseConfig(
        display,
        attrs.at(0),
        config,
        1,
        count,
      ) != 0 && !count > 0,
      "eglChooseConfig",
    )
    !config
  }

  def open(address: Long): Resource[IO, EglSession] =
    for {
      _ <- Resource.onFinalize(IO(eglReleaseThread()).void)
      display <- Resource.make(IO {
        val dpy = eglGetPlatformDisplay(Wayland, address.toPtr[Byte], null)
        verify(dpy != null, "eglGetPlatformDisplay")
        dpy
      })(dpy => IO(eglTerminate(dpy)).void)
      config <- Resource.eval(IO(choose(display)))
      context <- Resource.make(IO {
        val attrs = Array(ClientVersion, 2, NoneAttr)
        val ctx = eglCreateContext(display, config, null, attrs.at(0))
        verify(ctx != null, "eglCreateContext")
        ctx
      })(ctx => IO(eglDestroyContext(display, ctx)).void)
      white <- Pixels.white
      session <- Resource.make(
        IO(new EglSession(display, config, context, white))
      )(s => IO(s.detach()))
    } yield session
}
