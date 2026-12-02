package morphir.knowledge.okf.internal

import kyo.*
import kyo.schema.*

import scala.annotation.tailrec

/**
 * A YAML value with its aliases expanded.
 *
 * A scalar keeps its text as written next to its YAML 1.2 core schema value. A key that OKF defines as a string needs
 * the text, because `okf_version: 1.0` and `title: 007` are numbers to the core schema. An extension key needs the
 * value.
 */
private[okf] enum YamlValue derives CanEqual:
  case Scalar(text: String, value: Structure.Value)
  case Sequence(items: Chunk[YamlValue])
  case Mapping(entries: Chunk[(String, YamlValue)])

  /** A null value, an empty string and an empty list are the same as an absent key (OKF v0.3 §11.2). */
  def isAbsent: Boolean =
    this match
      case Scalar(text, value) => text.isEmpty || value == Structure.Value.Null
      case Sequence(items)     => items.isEmpty
      case Mapping(_)          => false

  def toStructure: Structure.Value =
    this match
      case Scalar(_, value) => value
      case Sequence(items)  => Structure.Value.Sequence(items.map(_.toStructure))
      case Mapping(entries) => Structure.Value.Record(entries.map((key, value) => (key, value.toStructure)))

  /** The value on one line, in the YAML flow style. Scalars are as written, without quotes. */
  def show: String =
    this match
      case Scalar(text, _)  => text
      case Sequence(items)  => items.map(_.show).mkString("[", ", ", "]")
      case Mapping(entries) => entries.map((key, value) => s"$key: ${value.show}").mkString("{", ", ", "}")

private[okf] object YamlValue:

  /** An alias can repeat a value that itself holds aliases, so a short text can stand for a huge value. */
  private val MaxValues: Int = 100000

  def parse(raw: String): Result[String, YamlValue] =
    Yaml.parse(raw) match
      case Result.Success(node)  => read(node, Expansion(Map.empty, 0)).map(_.value)
      case Result.Failure(error) => Result.fail(error.toString)
      case Result.Panic(error)   => Result.Panic(error)

  /** The anchors defined so far, each with its value and size, and the number of values read so far. */
  private final case class Expansion(anchors: Map[String, (value: YamlValue, size: Int)], size: Int):

    def grow(by: Int): Expansion = copy(size = size + by)

    def define(anchor: Maybe[Yaml.Anchor], value: YamlValue, size: Int): Expansion =
      anchor match
        case Present(name) => copy(anchors = anchors.updated(name.value, (value = value, size = size)))
        case Absent        => this

  private type Step = (value: YamlValue, expansion: Expansion)

  private def read(node: Yaml.Node, before: Expansion): Result[String, Step] =
    node match
      case Yaml.Node.Scalar(text, meta) =>
        val value = Scalar(text, coreValue(text, meta))
        Result.succeed((value = value, expansion = before.grow(1).define(meta.anchor, value, 1)))
      case Yaml.Node.Sequence(elements, meta) =>
        readAll(elements, before.grow(1)).map { (items, after) =>
          val value = Sequence(items)
          (value = value, expansion = after.define(meta.anchor, value, after.size - before.size))
        }
      case Yaml.Node.Mapping(entries, meta) =>
        // Kyo's parser accepts only scalar keys, and an alias there can only repeat one.
        readAll(entries.flatMap((key, value) => Chunk(key, value)), before.grow(1)).map { (flat, after) =>
          val value = Mapping(Chunk.from(flat.grouped(2).map(pair => (pair(0).show, pair(1)))))
          (value = value, expansion = after.define(meta.anchor, value, after.size - before.size))
        }
      case Yaml.Node.Alias(name, mark) =>
        before.anchors.get(name.value) match
          case Some((_, size)) if before.size + size > MaxValues =>
            Result.fail(s"aliases expand to more than $MaxValues values")
          case Some((value, size)) => Result.succeed((value = value, expansion = before.grow(size)))
          case None => Result.fail(s"unknown alias '${name.value}' at line ${mark.line}, column ${mark.column}")

  private def readAll(nodes: Chunk[Yaml.Node], before: Expansion): Result[String, (Chunk[YamlValue], Expansion)] =
    @tailrec def loop(
        rest: List[Yaml.Node],
        done: List[YamlValue],
        expansion: Expansion
    ): Result[String, (Chunk[YamlValue], Expansion)] =
      rest match
        case Nil          => Result.succeed((Chunk.from(done.reverse), expansion))
        case node :: tail =>
          read(node, expansion) match
            case Result.Success((value, after)) => loop(tail, value :: done, after)
            case Result.Failure(error)          => Result.fail(error)
            case Result.Panic(error)            => Result.Panic(error)
    loop(nodes.toList, Nil, before)

  private val StringTags: Set[String] = Set("!", "!!str", "tag:yaml.org,2002:str", "!<tag:yaml.org,2002:str>")

  private val CoreTags: Set[String] =
    Set("null", "bool", "int", "float")
      .flatMap(name => Set(s"!!$name", s"tag:yaml.org,2002:$name", s"!<tag:yaml.org,2002:$name>"))

  private def coreValue(text: String, meta: Yaml.ScalarMeta): Structure.Value =
    val tag = meta.tag.map(_.value)
    if tag.exists(StringTags.contains) then Structure.Value.Str(text)
    else if tag.exists(CoreTags.contains) || meta.style == Yaml.ScalarStyle.Plain then resolve(text)
    else Structure.Value.Str(text)

  private val Decimal     = """[-+]?[0-9]+""".r
  private val Octal       = """0o([0-7]+)""".r
  private val Hexadecimal = """0x([0-9a-fA-F]+)""".r
  private val Float       = """[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?""".r

  /** The YAML 1.2 core schema (§10.3.2 of the YAML specification). */
  private def resolve(text: String): Structure.Value =
    text match
      case "" | "~" | "null" | "Null" | "NULL" => Structure.Value.Null
      case "true" | "True" | "TRUE"            => Structure.Value.Bool(true)
      case "false" | "False" | "FALSE"         => Structure.Value.Bool(false)
      case ".inf" | ".Inf" | ".INF"            => Structure.Value.Decimal(Double.PositiveInfinity)
      case "+.inf" | "+.Inf" | "+.INF"         => Structure.Value.Decimal(Double.PositiveInfinity)
      case "-.inf" | "-.Inf" | "-.INF"         => Structure.Value.Decimal(Double.NegativeInfinity)
      case ".nan" | ".NaN" | ".NAN"            => Structure.Value.Decimal(Double.NaN)
      case Decimal()                           => integer(BigInt(text.stripPrefix("+")))
      case Octal(digits)                       => integer(BigInt(digits, 8))
      case Hexadecimal(digits)                 => integer(BigInt(digits, 16))
      case Float()                             => Structure.Value.Decimal(text.toDouble)
      case _                                   => Structure.Value.Str(text)

  private def integer(value: BigInt): Structure.Value =
    if value.isValidLong then Structure.Value.Integer(value.toLong) else Structure.Value.BigNum(BigDecimal(value))
