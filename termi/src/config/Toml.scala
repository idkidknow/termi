package termi.config

import io.github.edadma.toml.{TomlParser, TomlValue}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}
import scala.collection.mutable
import scala.util.control.NonFatal

final class ConfigError(message: String)
    extends IllegalArgumentException(message)

private object Toml {
  import TomlValue.*

  private def parse(bytes: Array[Byte]): Map[String, TomlValue] = {
    val input = UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes)).toString
    TomlParser.parse(input).fold(msg => throw new ConfigError(msg), _.root)
  }

  /** Cache syntax only. Paths such as the working directory need validation on
   *  every save.
   */
  final class Reload {
    private var recent = List.empty[(Array[Byte], Map[String, TomlValue])]

    private def cached(bytes: Array[Byte]): Map[String, TomlValue] =
      recent.find((key, _) => java.util.Arrays.equals(bytes, key)) match {
        case Some((_, root)) => root
        case None =>
          val root = parse(bytes)
          if (bytes.length <= 65536) recent = (bytes, root) :: recent.take(1)
          root
      }

    def apply(path: String): Options = read(path, optional = false, cached).get
  }

  def load(path: String, optional: Boolean): Option[Options] =
    read(path, optional, parse)

  private def read(
      path: String,
      optional: Boolean,
      decode: Array[Byte] => Map[String, TomlValue],
  ): Option[Options] = {
    val file = Paths.get(path)
    if (optional && Files.notExists(file)) None
    else
      try {
        if (path != "/dev/null" && !Files.isRegularFile(file))
          throw new ConfigError("expected a regular TOML file")
        val root = decode(Files.readAllBytes(file))
        Some(new Table("", root).read(Options.decode))
      } catch {
        case NonFatal(e) => throw new ConfigError(s"$path: ${e.getMessage}")
      }
  }

  final class Value(val name: String, value: TomlValue) {
    def invalid(expected: String): Nothing =
      throw new ConfigError(s"$name: expected $expected")

    def string: String = value match {
      case Str(s) if s.contains('\u0000') => invalid("a string without NUL")
      case Str(s) => s
      case _ => invalid("a string")
    }
    def nonEmpty: String = {
      val text = string
      if (text.trim.isEmpty) invalid("a non-empty string")
      text
    }
    def strings: List[String] = value match {
      case Arr(values) =>
        values.zipWithIndex.map((v, i) => new Value(s"$name[$i]", v).string)
      case _ => invalid("an array of strings")
    }
    def bindings: List[String] = value match {
      case Str(_) => List(string)
      case _ => strings
    }
    def bool: Boolean = value match {
      case Bool(b) => b
      case _ => invalid("true or false")
    }
    def integer(low: Int, high: Int): Int = value match {
      case Num(n) if n >= low && n <= high => n.toInt
      case _ => invalid(s"an integer in $low..$high")
    }
    def opacity: Double = value match {
      case Num(n) if n == 0 || n == 1 => n.toDouble
      case FloatVal(n) if n >= 0 && n <= 1 => n
      case _ => invalid("a number in 0..1")
    }
    def color: Int = {
      val s = string
      if (
        s.length != 7 || s.head != '#' || !s.tail
          .forall(c => "0123456789abcdefABCDEF".contains(c))
      )
        invalid("a color such as \"#93a4ff\"")
      Integer.parseInt(s.tail, 16)
    }
    def oneOf[A](choices: (String, A)*): A = {
      val s = string
      choices
        .find(_._1 == s)
        .map(_._2)
        .getOrElse(invalid(choices.map(_._1).mkString("one of ", ", ", "")))
    }
    def table: Table = value match {
      case Obj(fields) => new Table(s"$name.", fields)
      case _ => invalid("a table")
    }
  }

  final class Table(
      prefix: String = "",
      values: Map[String, TomlValue] = Map.empty,
  ) {
    private val fields =
      mutable.LinkedHashMap.from(values.iterator.map { (key, value) =>
        if (key.contains('\u0000')) throw new ConfigError("key contains NUL")
        key -> new Value(prefix + key, value)
      })

    def read[A](decode: Table => A): A = {
      val result = decode(this)
      fields.valuesIterator
        .nextOption()
        .foreach(v => throw new ConfigError(s"unknown setting '${v.name}'"))
      result
    }
    def section[A](key: String)(f: Table => A): A =
      take(key).fold(new Table)(_.table).read(f)
    def take(key: String): Option[Value] = fields.remove(key)
    def text(key: String, default: String): String =
      take(key).fold(default)(_.nonEmpty)
    def bool(key: String, default: Boolean): Boolean =
      take(key).fold(default)(_.bool)
    def int(key: String, default: Int, low: Int, high: Int): Int =
      take(key).fold(default)(_.integer(low, high))
    def color(key: String, default: Int): Int = take(key).fold(default)(_.color)
    def strings: Map[String, String] = {
      val result = fields.iterator.map((k, v) => k -> v.string).toMap
      fields.clear()
      result
    }
  }
}
