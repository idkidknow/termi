package termi.graphics

import scala.collection.mutable
import scala.scalanative.unsafe.*
import termi.Grid
import termi.bindings.Gles.*
import termi.bindings.Pixman

/** Atlas texel (0, 0) is reserved for solid rectangles. */
private[termi] final class Gpu private[graphics] (
    white: Pixman.Image,
    present: () => Unit,
) extends Canvas {
  import Gpu.*

  private val vertices = new Array[Int](Batch * 6 * 3)
  private val viewport = pipeline(vertices)
  private val slots = mutable.LongMap.empty[Slot]
  private var offset = 0
  private var x = 1
  private var y = 0
  private var rowHeight = 0

  def name: String = fromCString(glGetString(Renderer))
  def swap(): Unit = present()

  def begin(grid: Grid, background: Int, opacity: Float): Unit = {
    glViewport(0, 0, grid.width, grid.height)
    glUniform2f(viewport, 2f / grid.width, -2f / grid.height)
    def channel(shift: Int) = opacity * ((background >>> shift) & 255) / 255f
    glClearColor(channel(16), channel(8), channel(0), opacity)
    glClear(ColorBufferBit)
  }

  def finish(): Unit = {
    if (offset > 0) glDrawArrays(Triangles, 0, offset / 3)
    offset = 0
  }

  def invalidate(): Unit = {
    slots.clear()
    x = 1
    y = 0
    rowHeight = 0
  }

  private def upload(g: Glyph): Slot = {
    if (x + g.width > Size) {
      x = 0
      y += rowHeight
      rowHeight = 0
    }
    if (y + g.height > Size || slots.size >= 6144) {
      // Submit references to the old texels before recycling them.
      finish()
      invalidate()
    }
    val slot = Slot(x, y)
    Pixels.withRgba(g, white) { data =>
      glTexSubImage2D(
        Texture2D,
        0,
        x,
        y,
        g.width,
        g.height,
        Rgba,
        UnsignedByte,
        data,
      )
    }
    slots(g.id) = slot
    x += g.width
    rowHeight = rowHeight.max(g.height)
    slot
  }

  def rect(left: Int, top: Int, width: Int, height: Int, color: Int): Unit =
    quad(left, top, width, height, color, White)

  private[graphics] def image(
      g: Glyph,
      left: Int,
      top: Int,
      color: Int,
      sourceX: Int,
      sourceY: Int,
      width: Int,
      height: Int,
  ): Unit =
    if (g.width < Size && g.height < Size) {
      val slot = slots.getOrElse(g.id, upload(g))
      quad(
        left,
        top,
        width,
        height,
        if (g.colored) 0xffffff else color,
        if (sourceX == 0 && sourceY == 0) slot
        else Slot(slot.u + sourceX, slot.v + sourceY),
      )
    }

  // Little-endian vertex layout: four signed 16-bit coordinates, then RGBA bytes.
  private def vertex(xy: Int, uv: Int, rgba: Int): Unit = {
    vertices(offset) = xy
    vertices(offset + 1) = uv
    vertices(offset + 2) = rgba
    offset += 3
  }

  private def quad(
      left: Int,
      top: Int,
      width: Int,
      height: Int,
      rgb: Int,
      slot: Slot,
  ): Unit = {
    if (offset == vertices.length) finish()
    val rgba = 0xff000000 | ((rgb & 255) << 16) | (rgb & 0xff00) | (rgb >>> 16)
    val right = left + width
    val bottom = top + height
    val u = slot.u
    val v = slot.v
    val u2 = if (slot eq White) 0 else u + width
    val v2 = if (slot eq White) 0 else v + height
    vertex(pack(left, top), pack(u, v), rgba)
    vertex(pack(right, top), pack(u2, v), rgba)
    vertex(pack(left, bottom), pack(u, v2), rgba)
    vertex(pack(left, bottom), pack(u, v2), rgba)
    vertex(pack(right, top), pack(u2, v), rgba)
    vertex(pack(right, bottom), pack(u2, v2), rgba)
  }
}

private object Gpu {
  private val Size = 1024
  private val Batch = 4096
  private final case class Slot(u: Int, v: Int)
  private val White = Slot(0, 0)
  private def pack(a: Int, b: Int): Int = (a & 0xffff) | (b << 16)

  private val Renderer = 0x1f01
  private val Texture2D = 0x0de1
  private val TextureMinFilter = 0x2801
  private val TextureMagFilter = 0x2800
  private val TextureWrapS = 0x2802
  private val TextureWrapT = 0x2803
  private val Nearest = 0x2600
  private val ClampToEdge = 0x812f
  private val Rgba = 0x1908
  private val UnsignedByte = 0x1401
  private val SignedShort = 0x1402
  private val Blend = 0x0be2
  private val OneMinusSrcAlpha = 0x0303
  private val ColorBufferBit = 0x4000
  private val Triangles = 4
  private val VertexShader = 0x8b31
  private val FragmentShader = 0x8b30
  private val CompileStatus = 0x8b81
  private val LinkStatus = 0x8b82

  private val vertexSource =
    s"""attribute vec4 pos;
       |attribute vec4 color;
       |uniform vec2 scale;
       |varying mediump vec2 uv;
       |varying lowp vec4 tint;
       |void main() {
       |  gl_Position = vec4(pos.xy * scale + vec2(-1., 1.), 0., 1.);
       |  uv = pos.zw / ${Size}.0;
       |  tint = color;
       |}""".stripMargin

  private val fragmentSource =
    """precision mediump float;
      |uniform sampler2D atlas;
      |varying mediump vec2 uv;
      |varying lowp vec4 tint;
      |void main() {
      |  gl_FragColor = texture2D(atlas, uv) * tint;
      |}""".stripMargin

  private def attach(program: Int, kind: Int, source: String): Unit = Zone {
    val id = glCreateShader(kind)
    try {
      val code = stackalloc[CString]()
      !code = toCString(source)
      glShaderSource(id, 1, code, null)
      glCompileShader(id)
      val status = stackalloc[Int]()
      glGetShaderiv(id, CompileStatus, status)
      if (!status == 0) {
        val log = stackalloc[Byte](1024)
        glGetShaderInfoLog(id, 1024, null, log)
        throw new java.io.IOException("GLES shader: " + fromCString(log))
      }
      glAttachShader(program, id)
    } finally glDeleteShader(id)
  }

  private def pipeline(vertices: Array[Int]): Int = {
    val program = glCreateProgram()
    attach(program, VertexShader, vertexSource)
    attach(program, FragmentShader, fragmentSource)
    glBindAttribLocation(program, 0, c"pos")
    glBindAttribLocation(program, 1, c"color")
    glLinkProgram(program)
    val linked = stackalloc[Int]()
    glGetProgramiv(program, LinkStatus, linked)
    if (!linked == 0) {
      val log = stackalloc[Byte](1024)
      glGetProgramInfoLog(program, 1024, null, log)
      throw new java.io.IOException("GLES link: " + fromCString(log))
    }
    glUseProgram(program)
    val viewport = glGetUniformLocation(program, c"scale")
    val texture = stackalloc[Int]()
    glGenTextures(1, texture)
    glBindTexture(Texture2D, !texture)
    glTexParameteri(Texture2D, TextureMinFilter, Nearest)
    glTexParameteri(Texture2D, TextureMagFilter, Nearest)
    glTexParameteri(Texture2D, TextureWrapS, ClampToEdge)
    glTexParameteri(Texture2D, TextureWrapT, ClampToEdge)
    glTexImage2D(Texture2D, 0, Rgba, Size, Size, 0, Rgba, UnsignedByte, null)
    val pixel = stackalloc[Int]()
    !pixel = -1
    glTexSubImage2D(
      Texture2D,
      0,
      0,
      0,
      1,
      1,
      Rgba,
      UnsignedByte,
      pixel.asInstanceOf[Ptr[Byte]],
    )
    glEnable(Blend)
    glBlendFunc(1, OneMinusSrcAlpha)
    glEnableVertexAttribArray(0)
    glEnableVertexAttribArray(1)
    val data = vertices.at(0).asInstanceOf[Ptr[Byte]]
    glVertexAttribPointer(0, 4, SignedShort, false, 12, data)
    glVertexAttribPointer(1, 4, UnsignedByte, true, 12, data + 8)
    val error = glGetError()
    if (error != 0)
      throw new java.io.IOException(f"GLES setup error 0x$error%04x")
    viewport
  }
}
