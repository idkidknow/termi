package termi.bindings

import scala.scalanative.unsafe.*

@extern
@link("EGL")
private[termi] object Egl {
  type Display = Ptr[Byte]
  type Context = Ptr[Byte]
  type Surface = Ptr[Byte]
  type Config = Ptr[Byte]

  def eglGetError(): Int = extern
  @blocking def eglGetPlatformDisplay(
      platform: Int,
      nativeDisplay: Ptr[Byte],
      attrs: Ptr[Long],
  ): Display = extern
  @blocking def eglInitialize(
      dpy: Display,
      major: Ptr[Int],
      minor: Ptr[Int],
  ): Int = extern
  def eglBindAPI(api: Int): Int = extern
  def eglChooseConfig(
      dpy: Display,
      attributes: Ptr[Int],
      configs: Ptr[Config],
      size: Int,
      count: Ptr[Int],
  ): Int = extern
  @blocking def eglCreateContext(
      dpy: Display,
      config: Config,
      share: Context,
      attributes: Ptr[Int],
  ): Context = extern
  @blocking def eglCreatePlatformWindowSurface(
      dpy: Display,
      config: Config,
      window: Ptr[Byte],
      attributes: Ptr[Long],
  ): Surface = extern
  @blocking def eglMakeCurrent(
      dpy: Display,
      draw: Surface,
      read: Surface,
      ctx: Context,
  ): Int = extern
  def eglSwapInterval(dpy: Display, interval: Int): Int = extern
  @blocking def eglSwapBuffers(dpy: Display, surface: Surface): Int = extern
  @blocking def eglDestroySurface(dpy: Display, surface: Surface): Int = extern
  @blocking def eglDestroyContext(dpy: Display, context: Context): Int = extern
  @blocking def eglTerminate(dpy: Display): Int = extern
  @blocking def eglReleaseThread(): Int = extern
}
