package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.internal.{LocatedYaml, YamlValue}

class LocatedYamlTests extends Test[Any]:

  /** Every key and every scalar that is not empty, with its line, in document order. */
  private def located(source: String): List[(String, Int)] =
    def all(node: LocatedYaml): Chunk[(String, Int)] =
      node match
        case LocatedYaml.Scalar(text, _, line) => if text.isEmpty then Chunk.empty else Chunk((text, line))
        case LocatedYaml.Sequence(items, _)    => items.flatMap(all)
        case LocatedYaml.Mapping(entries, _)   => entries.flatMap(entry => (entry.key, entry.line) +: all(entry.value))
    all(Fixtures.get(LocatedYaml.parse(source))).toList

  /** Each key and scalar of `source` starts with its own line number, so the source says what the result must be. */
  private def agrees(source: String): Boolean =
    val found = located(source)
    found.nonEmpty && found.forall((text, line) => text.takeWhile(_.isDigit) == line.toString)

  private def lineOfRoot(source: String): Int = Fixtures.get(LocatedYaml.parse(source)).line

  "LocatedYaml" - {
    "gives the lines of a block mapping" in
      assert(agrees("1a: 1b\n2c:\n  3d: 3e\n\n5f:\n\n  7g: 7h\n"))
    "gives the line of the first key of a mapping in a list" in {
      assert(agrees("1a:\n  - 2b: 2c\n    3d: 3e\n  -\n    5f: 5g\n"))
      assert(agrees("- 1a: 1b\n- 2a:\n    3b: 3c\n- 4a\n"))
    }
    "gives the lines in a flow mapping over several lines" in
      assert(agrees("1a: { 1b: 1c,\n  2d: 2e, 2f: [2g,\n  3h], 3i: { 3j: 3k }\n  }\n5l: 5m\n"))
    "gives the lines when the whole text is a flow mapping" in
      assert(agrees("{1a: 1b,\n 2c: [ {2d: 2e,\n 3f: 3g}, {3h: 3i} ]}\n"))
    "skips comments, also those that hold flow characters" in
      assert(agrees("# {a: b}\n2a: # }\n  3b: [3c, # ] 3x\n  4d, # {\n  # 5x: }\n  6e]\n7f: 7g # 7x\n"))
    "reads a # inside a word as text" in
      assert(agrees("1a: [1b#x,\n 2c]\n3d#: 3e\n"))
    "skips quoted text with flow characters, escapes and line breaks" in {
      assert(agrees("1a: { \"1b }, \\\" x: {\": '1c '' ] # ',\n  '2d, {': \"2e\" }\n3f: 3g\n"))
      assert(agrees("1a: \"1b\n  x\n  y\"\n4c: ['4d\n  x',\n  6e]\n"))
    }
    "skips plain text over several lines" in
      assert(agrees("1a: 1b\n  x\n\n  y\n5c: [5d\n  x, 6e]\n"))
    "skips block text" in {
      assert(agrees("1a: |\n  1x: y\n  - { z\n4b: 4c\n"))
      assert(agrees("1a:\n  - >- # why\n    2x: y\n\n    z\n  - 6b\n"))
    }
    "reads empty values" in {
      assert(agrees("1a:\n2b:\n3c: {3d: , 3e, 3f: 3g}\n4h: []\n5i: {}\n6j: \"\"\n7k: 7l\n"))
      val Result.Success(LocatedYaml.Mapping(entries, _)) = LocatedYaml.parse("a:\nb: ''\n"): @unchecked
      assert(entries.map(_.value) == Chunk(LocatedYaml.Scalar("", true, 1), LocatedYaml.Scalar("", false, 2)))
    }
    "reads an empty key" in
      assert(located("{\"\": 1b,\n 2c: 2d}") == List(("", 1), ("1b", 1), ("2c", 2), ("2d", 2)))
    "reads a pair in a flow list, and text with a colon" in
      assert(agrees("1a: [1b: 1c, 1http://x,\n 2d:e, {2f}]\n3g: 3h\n"))
    "skips tags and anchors" in
      assert(agrees("1a: !!str 1b\n2c: &x 2d\n3e: &y\n  4f: 4g\n5h: !<tag:yaml.org,2002:str> 5i\n6j: &z [6k,\n 7l]\n"))
    "reads directives, document markers and Windows line ends" in {
      assert(agrees("%YAML 1.2\n---\n3a: {3b: 3c,\n 4d: 4e}\n...\n"))
      assert(agrees("1a: 1b\r\n2c: {2d: 2e,\r\n 3f: 3g}\r\n4h: 4i\r\n"))
    }
    "gives the line where a mapping or a list starts" in {
      assert(lineOfRoot("\n# x\n{a: b}\n") == 3)
      assert(lineOfRoot("\n- a\n") == 2)
      val Result.Success(LocatedYaml.Mapping(entries, 1)) =
        LocatedYaml.parse("a:\n  - b: c\nd:\n  {e: f}\ng: [\n  h]\n"): @unchecked
      assert(entries.map(_.value.line) == Chunk(2, 4, 5))
    }
    "keeps whether a scalar is plain" in {
      val Result.Success(LocatedYaml.Sequence(items, _)) = LocatedYaml.parse("[true, 'true']"): @unchecked
      assert(items == Chunk(LocatedYaml.Scalar("true", true, 1), LocatedYaml.Scalar("true", false, 1)))
    }
    "refuses aliases with their line" in
      assert(LocatedYaml.parse("a: &x 1\nb: [2,\n  *x]\n").failure.map(_.line) == Present(Present(3)))
    "gives the line of a syntax error" in
      assert(LocatedYaml.parse("a: 1\nb: [unclosed\n").failure.map(_.line) == Present(Present(2)))
  }
