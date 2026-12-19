//| moduleDeps: [References.scala]
//| forkArgs: ["--enable-native-access=ALL-UNNAMED"]

import java.lang.foreign.Arena
import java.util.{Base64, HexFormat}
import mainargs.{arg, Flag}
import scala.util.Using
import termi.reference.{Ghostty, Grid, VTerm}

private def cases: Seq[(String, String)] = {
  val inputs = Vector.newBuilder[(String, String)]
  def add(name: String, value: String): Unit = inputs += name -> value
  add("pos", "\u001b[10;20H\u001b[6n")
  add("DECOM", "\u001b[4;15r\u001b[?6h\u001b[5;1H\u001b[6n")
  add("H-margins", "\u001b[?69h\u001b[7;30s\u001b[?6h\u001b[2;4H\u001b[6n")
  add("1049", "\u001b[7;12H\u001b[?1049h\u001b[4;1H\u001b[?1049l\u001b[6n")
  for (
    text <- Seq(
      "a中e\u0301!",
      "👩‍💻",
      "👨‍👩‍👧‍👦",
      "❤️",
      "👍🏽",
      "🇨🇳",
      "1️⃣",
    )
  ) {
    add(text, text + "\u001b[6n")
    add(text + " /2027", "\u001b[?2027h" + text + "\u001b[6n")
  }
  for (
    style <- Seq(
      "4:2",
      "4:3",
      "4:3;58:2::10:20:30",
      "4:5",
      "2",
      "5",
      "73",
      "38:2::11:22:33",
    )
  )
    add("sgr " + style, "\u001b[" + style + "m\u001bP$qm\u001b\\")
  for (
    mode <- Seq(1, 7, 12, 25, 47, 66, 69, 1004, 1006, 1007, 1016, 1049, 2004,
      2026, 2027, 2031, 2048)
  )
    add(s"?$mode", s"\u001b[?$mode$$p")
  for (mode <- Seq(14, 16, 18)) add(s"${mode}t", s"\u001b[${mode}t")
  add(
    "resize subscription",
    "\u001b[?2048h\u001b[?2048$p\u001b[?2048h\u001b[?2048l\u001b[?2048$p",
  )
  add("theme query", "\u001b[?996n")
  add(
    "theme subscription",
    "\u001b[?2031h\u001b[?2031$p\u001b[?2031l\u001b[?2031$p",
  )
  add("pointer shapes", "\u001b]22;pointer\u0007\u001b]22;?__current__\u0007")
  add(
    "shell marks",
    "\u001b]133;A\u0007$ \u001b]133;B\u0007run\r\n\u001b]133;C\u001b\\中文\r\n\u001b]133;D;1\u0007\u001b[6n",
  )
  add(
    "shell cwd",
    "left\u001b]7;file://example.test/src%20dir\u001b\\right\u001b[6n",
  )
  add("pixel mode", "\u001b[?1006h\u001b[?1016h\u001b[?1016$p\u001b[?1006$p")
  add("default colors", "\u001b]10;?;?;?\u001b\\")
  add("kitty flags", "\u001b[>1u\u001b[?u\u001b[<u")
  add("XTGETTCAP Tc", "\u001bP+q5463\u001b\\")
  add("XTGETTCAP multiple", "\u001bP+q544e;436f;5463;4d73;536d756c78\u001b\\")
  add("OSC 52 write", "\u001b]52;c;5Lit\u0007OK")
  add("OSC 52 read", "\u001b]52;c;?\u001b\\\u001b[5n")
  add("XTVERSION", "\u001b[>q")
  add("palette query", "\u001b]4;1;?\u001b\\")
  add("palette multi", "\u001b]4;1;?;2;?\u001b\\")
  add(
    "palette set",
    "\u001b]4;1;rgb:01/02/03\u001b\\\u001b]4;1;?\u001b\\\u001b]104;1\u001b\\",
  )
  add(
    "fg set",
    "\u001b]10;rgb:01/02/03\u001b\\\u001b]10;?\u001b\\\u001b]110\u001b\\",
  )
  add("color names", "\u001b]10;red;navy blue;#abc\u0007\u001b]10;?;?;?\u0007")
  add(
    "reset defaults",
    "\u001b]10;#123;#456;#789\u0007\u001b]110\u0007\u001b]111\u0007\u001b]112\u0007\u001b]10;?;?;?\u0007",
  )
  add("palette write then query", "\u001b]4;1;#010203;1;?;2;#abc;2;?\u0007")
  add(
    "palette reset",
    "\u001b]4;1;#222;2;#333\u0007\u001b]104;1\u0007\u001b]4;1;?;2;?\u0007\u001b]104\u0007\u001b]4;2;?\u0007",
  )
  add("restore", "\u001b[2;5H\u001b[s\u001b[9;1H\u001b[u\u001b[6n")
  add("no-wrap", "\u001b[?7l\u001b[1;80HxY\u001b[6n")
  add("pending-wrap", "\u001b[1;80Hx\u001b[31mY\u001b[6n")
  add("repeat", "+\u001b[b\u001b[10b\u001b[6n")
  add("erase half", "a中b\u001b[1;3H\u001b[X")
  add("insert/delete", "0123456789\r\u001b[2C\u001b[2@xy\u001b[3P")
  add("scroll region", "one\r\ntwo\r\nthree\u001b[2;3r\u001b[3;1H\nfour")
  add("alternate text", "main\u001b[?1049halt\u001b[?1049l")
  add("wrap wide", "X" * 79 + "中e\u0301")
  add("overwrite wide", "a中b\r\u001b[2C!")
  add("flag pairs", "\u001b[?2027h🇨🇳🇬🇧!")
  add("variation at margin", "\u001b[?2027h" + "a" * 79 + "❤️!")
  add("Hangul and Indic", "\u001b[?2027h각क्ष")
  add("wrapped family", "\u001b[?2027h" + "a" * 78 + "👨‍👩‍👧‍👦!")
  inputs.result()
}

private val common = Seq(
  "pos",
  "1049",
  "a中e\u0301!",
  "no-wrap",
  "pending-wrap",
  "insert/delete",
  "scroll region",
  "alternate text",
  "wrap wide",
  "shell marks",
  "shell cwd",
)

private def termiSnapshot(input: os.Path): ujson.Obj = {
  val probe =
    os.pwd / "out" / "tests" / "vtprobe" / "nativeLink.dest" / "vtprobe"
  val lines =
    os.proc(probe, input).call(timeout = 10000).out.text().split("\n", -1)
  val Array(x, y) = lines(0).split(" ").map(_.toInt)
  Grid.snapshot(
    x,
    y,
    Base64.getDecoder.decode(lines(1)),
    lines.slice(2, lines.length - 1).toVector,
  )
}

def main(
    @arg(
      name = "check-common",
      doc = "Require identical shared cursor, screen and editing operations",
    ) checkCommon: Flag = Flag(),
    @arg(doc = "Save inputs and snapshots to this file") json: Option[String] =
      None,
): Unit = {
  val records = ujson.Obj()
  val libraries = Seq("libvterm", "ghostty")
  val fields = Seq("cursor", "reply", "rows")
  val input = os.temp()
  try
    Using.resource(Arena.ofConfined()) { arena =>
      val vterm = new VTerm(arena)
      val ghostty = new Ghostty(arena)
      for ((name, value) <- cases) {
        val bytes = ("\u001bc" + value).getBytes("UTF-8")
        os.write.over(input, bytes)
        val row = ujson.Obj(
          "input" -> HexFormat.of().formatHex(bytes),
          "termi" -> termiSnapshot(input),
          "libvterm" -> vterm.feed(bytes),
          "ghostty" -> ghostty.feed(bytes),
        )
        records(name) = row
        val changed = fields.filter(field =>
          libraries.exists(lib => row(lib)(field) != row("termi")(field))
        )
        if (changed.nonEmpty) println(f"$name%-28s ${changed.mkString(", ")}%s")
      }
    }
  finally os.remove(input)
  val rows = records.obj.values
  for (lib <- libraries) {
    val same = rows.count(row => row(lib) == row("termi"))
    val matches = fields.map(field =>
      field + "=" + rows.count(row => row(lib)(field) == row("termi")(field))
    )
    println(
      s"$same/${rows.size} identical to $lib, field matches: ${matches.mkString(", ")}"
    )
  }
  json.foreach(path =>
    os.write
      .over(os.Path(path, os.pwd), ujson.write(records, indent = 2) + "\n")
  )
  if (checkCommon.value) for (name <- common; lib <- libraries) {
    val row = records(name)
    require(
      row(lib) == row("termi"),
      s"Shared behaviour diverged from $lib: $name",
    )
  }
}
