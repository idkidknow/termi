package termi.reference

import java.io.ByteArrayOutputStream
import java.lang.foreign.*
import java.lang.foreign.ValueLayout.*
import java.lang.invoke.{MethodHandle, MethodHandles}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.HexFormat
import scala.util.Using

object Grid {
  val cols = 80
  val rows = 24

  def snapshot(
      x: Int,
      y: Int,
      reply: Array[Byte],
      text: Seq[String],
  ): ujson.Obj = {
    require(text.length == rows)
    ujson.Obj(
      "cursor" -> ujson.Arr(x, y),
      "reply" -> HexFormat.of().formatHex(reply),
      "rows" -> ujson.Arr.from(
        text.map(line => line.take(line.lastIndexWhere(_ != ' ') + 1))
      ),
    )
  }
}

private class Library(path: String, prefix: String, arena: Arena) {
  private val symbols = SymbolLookup.libraryLookup(Path.of(path), arena)
  private val linker = Linker.nativeLinker()

  private def bind(name: String, signature: FunctionDescriptor): MethodHandle =
    linker.downcallHandle(symbols.find(prefix + name).orElseThrow(), signature)

  def function(
      name: String,
      result: MemoryLayout,
      args: MemoryLayout*
  ): MethodHandle =
    bind(name, FunctionDescriptor.of(result, args*))

  def procedure(name: String, args: MemoryLayout*): MethodHandle =
    bind(name, FunctionDescriptor.ofVoid(args*))
}

final class VTerm(lifetime: Arena) {
  import Grid.*
  private val api = new Library(sys.env("TERMI_VTERM"), "vterm_", lifetime)
  private val rectLayout =
    MemoryLayout.structLayout(JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT)
  private val create = api.function("new", ADDRESS, JAVA_INT, JAVA_INT)
  private val free = api.procedure("free", ADDRESS)
  private val setUtf8 = api.procedure("set_utf8", ADDRESS, JAVA_INT)
  private val screen = api.function("obtain_screen", ADDRESS, ADDRESS)
  private val alternate =
    api.procedure("screen_enable_altscreen", ADDRESS, JAVA_INT)
  private val reset = api.procedure("screen_reset", ADDRESS, JAVA_INT)
  private val input =
    api.function("input_write", JAVA_LONG, ADDRESS, ADDRESS, JAVA_LONG)
  private val output =
    api.function("output_read", JAVA_LONG, ADDRESS, ADDRESS, JAVA_LONG)
  private val state = api.function("obtain_state", ADDRESS, ADDRESS)
  private val cursor = api.procedure("state_get_cursorpos", ADDRESS, ADDRESS)
  private val text = api.function(
    "screen_get_text",
    JAVA_LONG,
    ADDRESS,
    ADDRESS,
    JAVA_LONG,
    rectLayout,
  )

  def feed(data: Array[Byte]): ujson.Obj = Using.resource(Arena.ofConfined()) {
    arena =>
      val vt = create.invoke(rows, cols).asInstanceOf[MemorySegment]
      require(vt != MemorySegment.NULL, "vterm_new failed")
      try {
        setUtf8.invoke(vt, 1)
        val grid = screen.invoke(vt).asInstanceOf[MemorySegment]
        alternate.invoke(grid, 1)
        reset.invoke(grid, 1)
        val raw = arena.allocateFrom(JAVA_BYTE, data*)
        val read = input.invoke(vt, raw, raw.byteSize()).asInstanceOf[Long]
        require(read == data.length)
        val buf = arena.allocate(65536L)
        val size = output.invoke(vt, buf, buf.byteSize()).asInstanceOf[Long]
        val reply = buf.asSlice(0, size).toArray(JAVA_BYTE)
        val pos = arena.allocate(JAVA_INT, 2)
        cursor.invoke(state.invoke(vt).asInstanceOf[MemorySegment], pos)
        val rect = arena.allocate(rectLayout)
        rect.set(JAVA_INT, 12, cols)
        val lines = Vector.tabulate(rows) { y =>
          rect.set(JAVA_INT, 0, y)
          rect.set(JAVA_INT, 4, y + 1)
          val length =
            text.invoke(grid, buf, buf.byteSize(), rect).asInstanceOf[Long]
          new String(buf.asSlice(0, length).toArray(JAVA_BYTE), UTF_8)
        }
        snapshot(pos.get(JAVA_INT, 4), pos.get(JAVA_INT, 0), reply, lines)
      } finally free.invoke(vt)
  }
}

private final class Effects {
  val reply = new ByteArrayOutputStream

  def output(
      terminal: MemorySegment,
      userdata: MemorySegment,
      bytes: MemorySegment,
      length: Long,
  ): Unit =
    reply.write(bytes.reinterpret(length).toArray(JAVA_BYTE))

  def dimensions(
      terminal: MemorySegment,
      userdata: MemorySegment,
      out: MemorySegment,
  ): Boolean = {
    val size = out.reinterpret(12)
    size.set(JAVA_SHORT, 0, Grid.rows.toShort)
    size.set(JAVA_SHORT, 2, Grid.cols.toShort)
    size.set(JAVA_INT, 4, 10)
    size.set(JAVA_INT, 8, 22)
    true
  }

  def callback(
      name: String,
      signature: FunctionDescriptor,
      lifetime: Arena,
  ): MemorySegment = {
    val method = MethodHandles
      .lookup()
      .findVirtual(classOf[Effects], name, signature.toMethodType)
      .bindTo(this)
    Linker.nativeLinker().upcallStub(method, signature, lifetime)
  }
}

final class Ghostty(lifetime: Arena) {
  import Grid.*
  private val api =
    new Library(sys.env("TERMI_GHOSTTY_VT"), "ghostty_", lifetime)
  // GhosttyPoint is passed by value. Its tagged union has two 64-bit padding words.
  private val coordinate = MemoryLayout.structLayout(
    JAVA_SHORT,
    MemoryLayout.paddingLayout(2),
    JAVA_INT,
  )
  private val pointLayout = MemoryLayout.structLayout(
    JAVA_INT,
    MemoryLayout.paddingLayout(4),
    MemoryLayout.unionLayout(
      coordinate,
      MemoryLayout.sequenceLayout(2, JAVA_LONG),
    ),
  )
  private val refLayout = MemoryLayout.structLayout(
    ADDRESS,
    JAVA_SHORT,
    JAVA_SHORT,
    MemoryLayout.paddingLayout(4),
  )
  private val create = api.function(
    "terminal_new",
    JAVA_INT,
    ADDRESS,
    ADDRESS,
    JAVA_SHORT,
    JAVA_SHORT,
  )
  private val free = api.procedure("terminal_free", ADDRESS)
  private val option =
    api.function("terminal_set", JAVA_INT, ADDRESS, JAVA_INT, ADDRESS)
  private val write =
    api.procedure("terminal_vt_write", ADDRESS, ADDRESS, JAVA_LONG)
  private val get =
    api.function("terminal_get", JAVA_INT, ADDRESS, JAVA_INT, ADDRESS)
  private val at =
    api.function("terminal_grid_ref", JAVA_INT, ADDRESS, pointLayout, ADDRESS)
  private val cell = api.function("grid_ref_cell", JAVA_INT, ADDRESS, ADDRESS)
  private val property =
    api.function("cell_get", JAVA_INT, JAVA_LONG, JAVA_INT, ADDRESS)
  private val graphemes = api.function(
    "grid_ref_graphemes",
    JAVA_INT,
    ADDRESS,
    ADDRESS,
    JAVA_LONG,
    ADDRESS,
  )

  private val writePty = 2
  private val reportSize = 7
  private val cursorX = 3
  private val cursorY = 4
  private val wide = 3
  private val spacerTail = 2

  private val effects = new Effects
  private val output = effects.callback(
    "output",
    FunctionDescriptor.ofVoid(ADDRESS, ADDRESS, ADDRESS, JAVA_LONG),
    lifetime,
  )
  private val dimensions = effects.callback(
    "dimensions",
    FunctionDescriptor.of(JAVA_BOOLEAN, ADDRESS, ADDRESS, ADDRESS),
    lifetime,
  )
  private def check(status: Int): Unit =
    require(status == 0, s"libghostty-vt returned $status")

  private def lines(vt: MemorySegment, arena: Arena): Seq[String] = {
    val point = arena.allocate(pointLayout)
    val ref = arena.allocate(refLayout)
    val packed = arena.allocate(JAVA_LONG)
    val width = arena.allocate(JAVA_INT)
    val buf = arena.allocate(JAVA_INT, 128)
    val length = arena.allocate(JAVA_LONG)
    Vector.tabulate(rows) { y =>
      point.set(JAVA_INT, 12, y)
      val row = new java.lang.StringBuilder
      for (x <- 0 until cols) {
        point.set(JAVA_SHORT, 8, x.toShort)
        check(at.invoke(vt, point, ref).asInstanceOf[Int])
        check(cell.invoke(ref, packed).asInstanceOf[Int])
        check(
          property
            .invoke(packed.get(JAVA_LONG, 0), wide, width)
            .asInstanceOf[Int]
        )
        if (width.get(JAVA_INT, 0) != spacerTail) {
          check(graphemes.invoke(ref, buf, 128L, length).asInstanceOf[Int])
          val count = length.get(JAVA_LONG, 0).toInt
          if (count == 0) row.append(' ')
          else
            for (i <- 0 until count)
              row.appendCodePoint(buf.getAtIndex(JAVA_INT, i))
        }
      }
      row.toString
    }
  }

  def feed(data: Array[Byte]): ujson.Obj = Using.resource(Arena.ofConfined()) {
    arena =>
      val handle = arena.allocate(ADDRESS)
      check(
        create
          .invoke(MemorySegment.NULL, handle, cols.toShort, rows.toShort)
          .asInstanceOf[Int]
      )
      val vt = handle.get(ADDRESS, 0)
      try {
        effects.reply.reset()
        check(option.invoke(vt, writePty, output).asInstanceOf[Int])
        check(option.invoke(vt, reportSize, dimensions).asInstanceOf[Int])
        val raw = arena.allocateFrom(JAVA_BYTE, data*)
        write.invoke(vt, raw, raw.byteSize())
        def cursor(key: Int): Int = {
          val value = arena.allocate(JAVA_SHORT)
          check(get.invoke(vt, key, value).asInstanceOf[Int])
          value.get(JAVA_SHORT, 0).toInt
        }
        snapshot(
          cursor(cursorX),
          cursor(cursorY),
          effects.reply.toByteArray,
          lines(vt, arena),
        )
      } finally free.invoke(vt)
  }
}
