package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  BundleLabel,
  ExpectedFinding,
  FieldKey,
  Filter,
  KeyDefinition,
  OkfPath,
  PackCheck,
  PackError,
  PackOrigin,
  PackProblem,
  PackRule,
  PackTest,
  RuleName,
  RulePack,
  Selector,
  Severity,
  Status
}

import scala.annotation.tailrec

/**
 * Reads the pack format strictly. It is a format for producers, so the OKF rule that a consumer accepts unknown keys
 * does not apply.
 *
 * The order of the checks is that of mission-control, so that both report the same problem for a text with several.
 */
private[okf] object PackReader:

  private type Read[+A] = Result[PackError, A]

  private type Entries = Chunk[LocatedYaml.Entry]

  def read(origin: PackOrigin, text: String): Read[RulePack] =
    LocatedYaml.parse(text.stripPrefix("﻿")) match
      case Result.Success(LocatedYaml.Scalar("", true, _))    => fail(1, PackProblem.Empty)
      case Result.Success(LocatedYaml.Mapping(entries, line)) => pack(origin, entries, line)
      case Result.Success(other)   => fail(other.line, PackProblem.WrongShape("the pack", "a mapping"))
      case Result.Failure(problem) => fail(problem.line.getOrElse(1), PackProblem.InvalidYaml(problem.message))
      case Result.Panic(error)     => Result.Panic(error)

  private def pack(origin: PackOrigin, entries: Entries, line: Int): Read[RulePack] =
    for
      _           <- onlyKeys(entries, "pack", "description", "vocabulary", "rules", "tests")
      name        <- required(entries, "pack", line)(text)
      rules       <- optional(entries, "rules")(rules)
      vocabulary  <- optional(entries, "vocabulary")(list(keyDefinition))
      tests       <- optional(entries, "tests")(list(test))
      description <- optional(entries, "description")(text)
    yield RulePack(
      origin,
      name,
      description,
      vocabulary.getOrElse(Chunk.empty),
      rules.getOrElse(Chunk.empty),
      tests.getOrElse(Chunk.empty)
    )

  private def rules(node: LocatedYaml, key: String): Read[Chunk[PackRule]] =
    @tailrec def loop(rest: List[LocatedYaml], done: Chunk[PackRule]): Read[Chunk[PackRule]] =
      rest match
        case Nil          => Result.succeed(done)
        case item :: tail =>
          rule(item) match
            case Result.Success((rule, lineOfName)) if done.exists(_.name == rule.name) =>
              fail(lineOfName, PackProblem.DuplicateRule(rule.name))
            case Result.Success((rule, _)) => loop(tail, done :+ rule)
            case Result.Failure(error)     => Result.fail(error)
            case Result.Panic(error)       => Result.Panic(error)
    items(node, key).flatMap(nodes => loop(nodes.toList, Chunk.empty))

  private val CheckKeys: Chunk[String] = Chunk("require", "one-of", "links", "unique", "section")

  private val RuleKeys: Chunk[String] =
    Chunk("name", "description", "severity", "select", "overridable", "replaces", "field") ++ CheckKeys

  /** The rule, and the line of its name. */
  private def rule(node: LocatedYaml): Read[(PackRule, Int)] =
    for
      entries     <- mapping(node, "rules")
      _           <- onlyKeys(entries, RuleKeys*)
      name        <- required(entries, "name", node.line)(ruleName)
      severity    <- optional(entries, "severity")(severity)
      description <- optional(entries, "description")(text)
      select      <- optional(entries, "select")(selector)
      check       <- check(name, entries, node.line)
      overridable <- optional(entries, "overridable")(boolean)
      replaces    <- optional(entries, "replaces")(ruleName)
    yield (
      PackRule(
        name,
        severity.getOrElse(Severity.Warning),
        description,
        select.getOrElse(Selector()),
        check,
        overridable.getOrElse(false),
        replaces,
        node.line
      ),
      find(entries, "name").map(_.line).getOrElse(node.line)
    )

  private def check(rule: RuleName, entries: Entries, line: Int): Read[PackCheck] =
    val present  = CheckKeys.filter(find(entries, _).isDefined)
    val hasField = find(entries, "field").isDefined
    if hasField && !present.contains("one-of") then fail(line, PackProblem.IncompleteOneOf(rule))
    else
      present.toList match
        case Nil                  => fail(line, PackProblem.NoCheck(rule))
        case List("require")      => required(entries, "require", line)(requireCheck)
        case List("links")        => required(entries, "links", line)(linksCheck(rule))
        case List("unique")       => required(entries, "unique", line)(fieldKey).map(PackCheck.Unique(_))
        case List("section")      => required(entries, "section", line)(text).map(PackCheck.Section(_))
        case List(_) if !hasField => fail(line, PackProblem.IncompleteOneOf(rule))
        case List(_)              =>
          for
            allowed <- required(entries, "one-of", line)(nonEmpty(text))
            field   <- required(entries, "field", line)(fieldKey)
          yield PackCheck.OneOf(field, allowed)
        case _ => fail(line, PackProblem.SeveralChecks(rule, present))

  private def requireCheck(node: LocatedYaml, key: String): Read[PackCheck] =
    for
      entries <- mapping(node, key)
      _       <- onlyKeys(entries, "fields")
      fields  <- required(entries, "fields", node.line)(nonEmpty(fieldKey))
    yield PackCheck.Require(fields)

  private def linksCheck(rule: RuleName)(node: LocatedYaml, key: String): Read[PackCheck] =
    for
      entries <- mapping(node, key)
      _       <- onlyKeys(entries, "to", "min", "max")
      to      <- required(entries, "to", node.line)(selector)
      min     <- optional(entries, "min")(count).map(_.getOrElse(1))
      max     <- optional(entries, "max")(count)
      links   <- if max.exists(_ < min) then fail(node.line, PackProblem.InvalidRange(rule))
      else Result.succeed(PackCheck.Links(to, min, max)): Read[PackCheck]
    yield links

  private def selector(node: LocatedYaml, key: String): Read[Selector] =
    for
      entries <- mapping(node, key)
      filters <- each(entries)(entry => text(entry.value, entry.key).flatMap(filter(entry, _)))
    yield Selector(filters)

  private def filter(entry: LocatedYaml.Entry, value: String): Read[Filter] =
    entry.key match
      case "type"   => Result.succeed(Filter.TypeIs(value))
      case "status" => Result.succeed(Filter.StatusIs(Status.parse(value)))
      case "tag"    => Result.succeed(Filter.HasTag(value))
      case "bundle" =>
        BundleLabel.parse(value).map(Filter.InBundle(_))
          .mapFailure(_ => PackError(entry.line, PackProblem.InvalidSelectorValue(entry.key, value)))
      case key =>
        FieldKey.parse(key).map(Filter.FieldIs(_, value))
          .mapFailure(_ => PackError(entry.line, PackProblem.InvalidFieldKey(key)))

  private def keyDefinition(node: LocatedYaml, key: String): Read[KeyDefinition] =
    for
      entries     <- mapping(node, key)
      _           <- onlyKeys(entries, "key", "values", "description")
      name        <- required(entries, "key", node.line)(fieldKey)
      values      <- optional(entries, "values")(oneOrMore(text))
      description <- optional(entries, "description")(text)
    yield KeyDefinition(name.value, values.getOrElse(Chunk.empty), description.getOrElse(""))

  private def test(node: LocatedYaml, key: String): Read[PackTest] =
    for
      entries <- mapping(node, key)
      _       <- onlyKeys(entries, "fixture", "expect")
      expect  <- optional(entries, "expect")(list(expectedFinding))
      fixture <- required(entries, "fixture", node.line)(text)
    yield PackTest(fixture, expect.getOrElse(Chunk.empty), node.line)

  private def expectedFinding(node: LocatedYaml, key: String): Read[ExpectedFinding] =
    for
      entries <- mapping(node, key)
      _       <- onlyKeys(entries, "rule", "path", "line")
      path    <- required(entries, "path", node.line)(bundlePath)
      rule    <- required(entries, "rule", node.line)(ruleName)
      line    <- optional(entries, "line")(count)
    yield ExpectedFinding(rule, path, line)

  // Values. Each of these takes a node and the key that it is the value of.

  private def mapping(node: LocatedYaml, key: String): Read[Entries] =
    node match
      case LocatedYaml.Mapping(entries, _) => Result.succeed(entries)
      case LocatedYaml.Scalar("", true, _) => Result.succeed(Chunk.empty)
      case other                           => fail(other.line, PackProblem.WrongShape(key, "a mapping"))

  private def items(node: LocatedYaml, key: String): Read[Chunk[LocatedYaml]] =
    node match
      case LocatedYaml.Sequence(items, _)  => Result.succeed(items)
      case LocatedYaml.Scalar("", true, _) => Result.succeed(Chunk.empty)
      case other                           => fail(other.line, PackProblem.WrongShape(key, "a list"))

  private def list[A](item: (LocatedYaml, String) => Read[A])(node: LocatedYaml, key: String): Read[Chunk[A]] =
    items(node, key).flatMap(nodes => each(nodes)(item(_, key)))

  /** A text stands for a list with one item. */
  private def oneOrMore[A](item: (LocatedYaml, String) => Read[A])(node: LocatedYaml, key: String): Read[Chunk[A]] =
    node match
      case LocatedYaml.Scalar(_, _, _) => item(node, key).map(Chunk(_))
      case _                           => list(item)(node, key)

  private def nonEmpty[A](item: (LocatedYaml, String) => Read[A])(node: LocatedYaml, key: String): Read[Chunk[A]] =
    oneOrMore(item)(node, key).flatMap(values =>
      if values.isEmpty then fail(node.line, PackProblem.WrongShape(key, "a list that is not empty"))
      else Result.succeed(values)
    )

  private def text(node: LocatedYaml, key: String): Read[String] =
    node match
      case LocatedYaml.Scalar(text, _, line) if text.isBlank => fail(line, PackProblem.BlankText(key))
      case LocatedYaml.Scalar(text, _, _)                    => Result.succeed(text)
      case other                                             => fail(other.line, PackProblem.WrongShape(key, "a text"))

  private def boolean(node: LocatedYaml, key: String): Read[Boolean] =
    node match
      case LocatedYaml.Scalar("true", true, _)  => Result.succeed(true)
      case LocatedYaml.Scalar("false", true, _) => Result.succeed(false)
      case other                                => fail(other.line, PackProblem.WrongShape(key, "true or false"))

  private val Count = "[0-9]{1,9}".r

  private def count(node: LocatedYaml, key: String): Read[Int] =
    node match
      case LocatedYaml.Scalar(text @ Count(), true, _) => Result.succeed(text.toInt)
      case LocatedYaml.Scalar(text, true, line)        => fail(line, PackProblem.InvalidCount(key, text))
      case other => fail(other.line, PackProblem.WrongShape(key, "a whole number"))

  private def fieldKey(node: LocatedYaml, key: String): Read[FieldKey] =
    text(node, key).flatMap(text =>
      FieldKey.parse(text).mapFailure(_ => PackError(node.line, PackProblem.InvalidFieldKey(text)))
    )

  private def ruleName(node: LocatedYaml, key: String): Read[RuleName] =
    text(node, key).flatMap(text =>
      RuleName.parse(text).mapFailure(_ => PackError(node.line, PackProblem.InvalidRuleName(text)))
    )

  private def severity(node: LocatedYaml, key: String): Read[Severity] =
    text(node, key).flatMap(text =>
      Maybe.fromOption(Severity.values.find(_.show == text)) match
        case Present(severity) => Result.succeed(severity)
        case Absent            => fail(node.line, PackProblem.InvalidSeverity(text))
    )

  private def bundlePath(node: LocatedYaml, key: String): Read[String] =
    text(node, key).flatMap(text =>
      OkfPath.normalize(OkfPath.segments(text)) match
        case Nil | ".." :: _ => fail(node.line, PackProblem.InvalidBundlePath(text))
        case segments        => Result.succeed(segments.mkString("/", "/", ""))
    )

  // Entries.

  private def fail(line: Int, problem: PackProblem): Read[Nothing] = Result.fail(PackError(line, problem))

  private def each[A, B](values: Chunk[A])(read: A => Read[B]): Read[Chunk[B]] =
    Result.collect(values.map(read)).map(Chunk.from(_))

  private def find(entries: Entries, key: String): Maybe[LocatedYaml.Entry] =
    Maybe.fromOption(entries.find(_.key == key))

  private def onlyKeys(entries: Entries, allowed: String*): Read[Unit] =
    Maybe.fromOption(entries.find(entry => !allowed.contains(entry.key))) match
      case Present(entry) => fail(entry.line, PackProblem.UnknownKey(entry.key))
      case Absent         => Result.succeed(())

  private def optional[A](entries: Entries, key: String)(read: (LocatedYaml, String) => Read[A]): Read[Maybe[A]] =
    find(entries, key) match
      case Present(entry) => read(entry.value, key).map(Present(_))
      case Absent         => Result.succeed(Absent)

  /** `line` is the line of the mapping. */
  private def required[A](entries: Entries, key: String, line: Int)(read: (LocatedYaml, String) => Read[A]): Read[A] =
    optional(entries, key)(read).flatMap {
      case Present(value) => Result.succeed(value)
      case Absent         => fail(line, PackProblem.MissingKey(key))
    }
