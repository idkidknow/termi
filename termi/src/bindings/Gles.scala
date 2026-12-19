package termi.bindings

import scala.scalanative.unsafe.*

@extern
@link("GLESv2")
private[termi] object Gles {
  def glGetString(name: Int): CString = extern
  def glGetError(): Int = extern
  def glCreateShader(kind: Int): Int = extern
  def glShaderSource(
      shader: Int,
      count: Int,
      strings: Ptr[CString],
      lengths: Ptr[Int],
  ): Unit = extern
  @blocking def glCompileShader(shader: Int): Unit = extern
  def glGetShaderiv(shader: Int, param: Int, result: Ptr[Int]): Unit = extern
  def glGetShaderInfoLog(
      shader: Int,
      size: Int,
      length: Ptr[Int],
      log: CString,
  ): Unit = extern
  def glDeleteShader(shader: Int): Unit = extern
  def glCreateProgram(): Int = extern
  def glAttachShader(program: Int, shader: Int): Unit = extern
  def glBindAttribLocation(program: Int, index: Int, name: CString): Unit =
    extern
  @blocking def glLinkProgram(program: Int): Unit = extern
  def glGetProgramiv(program: Int, param: Int, result: Ptr[Int]): Unit = extern
  def glGetProgramInfoLog(
      program: Int,
      size: Int,
      length: Ptr[Int],
      log: CString,
  ): Unit = extern
  def glUseProgram(program: Int): Unit = extern
  def glGetUniformLocation(program: Int, name: CString): Int = extern
  def glGenTextures(n: Int, textures: Ptr[Int]): Unit = extern
  def glBindTexture(target: Int, texture: Int): Unit = extern
  def glTexParameteri(target: Int, param: Int, value: Int): Unit = extern
  def glTexImage2D(
      target: Int,
      level: Int,
      internalFormat: Int,
      width: Int,
      height: Int,
      border: Int,
      format: Int,
      kind: Int,
      data: Ptr[Byte],
  ): Unit = extern
  def glTexSubImage2D(
      target: Int,
      level: Int,
      x: Int,
      y: Int,
      width: Int,
      height: Int,
      format: Int,
      kind: Int,
      data: Ptr[Byte],
  ): Unit = extern
  def glEnable(cap: Int): Unit = extern
  def glBlendFunc(source: Int, destination: Int): Unit = extern
  def glEnableVertexAttribArray(index: Int): Unit = extern
  def glVertexAttribPointer(
      index: Int,
      size: Int,
      kind: Int,
      normalized: Boolean,
      stride: Int,
      pointer: Ptr[Byte],
  ): Unit = extern
  def glDrawArrays(mode: Int, first: Int, count: Int): Unit = extern
  def glViewport(x: Int, y: Int, width: Int, height: Int): Unit = extern
  def glUniform2f(location: Int, x: Float, y: Float): Unit = extern
  def glClearColor(r: Float, g: Float, b: Float, a: Float): Unit = extern
  def glClear(mask: Int): Unit = extern
}
