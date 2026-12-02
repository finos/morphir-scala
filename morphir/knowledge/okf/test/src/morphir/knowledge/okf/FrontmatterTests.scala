package morphir.knowledge.okf

import kyo.*
import kyo.test.*

class FrontmatterTests extends Test[Any]:

  private def concept(frontmatter: String): Concept =
    Concept.parse("note.md", s"---\n$frontmatter\n---\n\nBody\n") match
      case Result.Success(value) => value
      case other                 => throw IllegalStateException(s"expected a concept, got $other")

  private def frontmatter(source: String): Frontmatter = concept(source).frontmatter

  "unknown keys" - {
    "a top-level extension key is available" in
      assert(
        frontmatter("type: Table\nx-acme-owner: team:data").extensions ==
          Map("x-acme-owner" -> Structure.Value.Str("team:data"))
      )
    "an unknown key inside a sources entry is accepted" in {
      val read = concept(
        "type: Table\nsources:\n  - resource: https://example.test/a\n    title: A\n    x-acme-score: 3"
      )
      assert(
        read.frontmatter.sources == Chunk(SourceRef(resource = "https://example.test/a", title = Present("A")))
      )
      assert(read.warnings.isEmpty)
    }
    "a key that is defined but not modelled is an extension" in {
      val extensions = frontmatter("type: Table\ngenerated: { by: agent, at: 2026-06-20 }").extensions
      val generated  = Structure.Value.Record(
        Chunk("by" -> Structure.Value.Str("agent"), "at" -> Structure.Value.Str("2026-06-20"))
      )
      assert(extensions == Map("generated" -> generated))
    }
    "an integer too large for a Long does not reject the document" in {
      val read = frontmatter("type: Table\nx-id: 12345678901234567890")
      assert(read.`type` == Present("Table"))
      assert(read.extensions == Map("x-id" -> Structure.Value.BigNum(BigDecimal("12345678901234567890"))))
    }
    "an alias to a collection does not reject the document" in {
      val read = frontmatter("type: Table\nx-a: &a [one, 2]\nx-b: *a")
      val list = Structure.Value.Sequence(Chunk(Structure.Value.Str("one"), Structure.Value.Integer(2)))
      assert(read.extensions == Map("x-a" -> list, "x-b" -> list))
    }
  }

  "absent, empty and single-item values" - {
    "a scalar tags value is one tag and is not split at commas" in
      assert(frontmatter("type: Table\ntags: sales, finance").tags == Chunk("sales, finance"))
    "a null value is absent" in {
      assert(frontmatter("type: Table\ndescription:").description == Absent)
      assert(frontmatter("type: Table\ndescription: ~").description == Absent)
    }
    "an empty string and an empty list are absent" in {
      val read = concept("type: Table\ntitle: \"\"\ndescription: []\ntags: []\nsources: []\nx-acme: []")
      assert(read.frontmatter == Frontmatter(`type` = Present("Table")))
      assert(read.warnings.isEmpty)
    }
    "null and empty items of a list are absent" in {
      val read = concept("type: Table\ntags: [a, \"\", ~, b]\nsources: [~]")
      assert(read.frontmatter.tags == Chunk("a", "b"))
      assert(read.frontmatter.sources.isEmpty)
      assert(read.warnings.isEmpty)
    }
    "one sources mapping is one source" in
      assert(
        frontmatter("type: Table\nsources:\n  id: spec\n  resource: https://example.test/spec").sources ==
          Chunk(SourceRef(id = Present("spec"), resource = "https://example.test/spec"))
      )
    "one verified event and one parameter are lists with one item" in {
      val extensions = frontmatter("type: T\nverified: { by: a, at: b }\nparameters: { name: n }").extensions
      val event      = Structure.Value.Record(Chunk("by" -> Structure.Value.Str("a"), "at" -> Structure.Value.Str("b")))
      val parameter  = Structure.Value.Record(Chunk("name" -> Structure.Value.Str("n")))
      assert(
        extensions == Map(
          "verified"   -> Structure.Value.Sequence(Chunk(event)),
          "parameters" -> Structure.Value.Sequence(Chunk(parameter))
        )
      )
    }
    "a modelled key keeps the text of a scalar as written" in {
      val read = frontmatter("type: 007\ntitle: True\nokf_version: 1.0\ntags: [1.10, 2026]")
      assert(read.`type` == Present("007"))
      assert(read.title == Present("True"))
      assert(read.okfVersion == Present("1.0"))
      assert(read.tags == Chunk("1.10", "2026"))
    }
    "a modelled key with a value of another shape is absent, with a warning" in {
      val read = concept("type: Table\ntitle: { en: Orders }\ntags: [a, { b: c }]")
      assert(read.frontmatter.title == Absent)
      assert(read.frontmatter.tags == Chunk("a"))
      assert(read.warnings == Chunk(OkfWarning.UnexpectedShape("title"), OkfWarning.UnexpectedShape("tags[1]")))
    }
  }

  "sources entries without a resource" - {
    "one bad source among good ones is ignored with a warning" in {
      val read = concept("type: Table\nsources:\n  - title: No resource\n  - resource: https://example.test/b")
      assert(read.frontmatter.sources == Chunk(SourceRef(resource = "https://example.test/b")))
      assert(read.warnings == Chunk(OkfWarning.SourceWithoutResource(0)))
    }
    "an empty resource and a scalar entry have no resource" in {
      val read = concept("type: Table\nsources:\n  - resource: \"\"\n  - https://example.test/b")
      assert(read.frontmatter.sources.isEmpty)
      assert(read.warnings == Chunk(OkfWarning.SourceWithoutResource(0), OkfWarning.SourceWithoutResource(1)))
    }
  }

  "a frontmatter block that is not a mapping" - {
    "a list is an error that names the file" in {
      Concept.parse("notes.md", "---\n- a\n- b\n---\n\nBody\n") match
        case Result.Failure(OkfError.InvalidFrontmatter(message, path, _)) =>
          assert(path == Present("notes.md"))
          assert(message.contains("mapping"))
        case _ => assert(false)
    }
    "a scalar is an error" in
      assert(Frontmatter.parse("just text").isFailure)
    "YAML that does not parse is an error that names the file" in {
      Concept.parse("notes.md", "---\ntitle: [unclosed\n---\n\nBody\n") match
        case Result.Failure(OkfError.InvalidFrontmatter(_, path, _)) => assert(path == Present("notes.md"))
        case _                                                       => assert(false)
    }
    "the error has a message without the source, and the line in the file" in {
      def error(source: String)               = Concept.parse("notes.md", s"---\n$source\n---\n").failure
      def invalid(message: String, line: Int) =
        Present(OkfError.InvalidFrontmatter(message, Present("notes.md"), Present(line)))
      assert(error("type: a\nb: [1\nc: 2") == invalid("Unterminated flow collection", 3))
      assert(error("type: a\nb: *nope") == invalid("unknown alias 'nope'", 3))
      assert(error("- a\n- b") == invalid("frontmatter is not a YAML mapping", 2))
      assert(
        Frontmatter.parse("type: a\nb: [1").failure ==
          Present(OkfError.InvalidFrontmatter("Unterminated flow collection", line = Present(2)))
      )
    }
    "an undefined alias is an error" in
      assert(Frontmatter.parse("type: *nope").isFailure)
    "an alias that contains itself is an error" in
      assert(Frontmatter.parse("x-a: &a [*a]").isFailure)
    "aliases that expand without limit are an error" in {
      val levels = (1 to 60).map(n => s"x-$n: &l$n [*l${n - 1}, *l${n - 1}]")
      assert(Frontmatter.parse(("x-0: &l0 [a, b]" +: levels).mkString("\n")).isFailure)
    }
    "an empty block and a block with only a comment are empty frontmatter" in {
      assert(Frontmatter.parse("") == Result.succeed(Frontmatter.empty))
      assert(Frontmatter.parse("# nothing\n") == Result.succeed(Frontmatter.empty))
    }
  }

  "extensions hold YAML 1.2 core schema values" in {
    val source =
      """a: 12
        |b: -3
        |c: 0x10
        |d: 0o17
        |e: 1.5
        |f: 1e3
        |g: true
        |h: "12"
        |i: !!str 12
        |j: yes
        |k: { l: ~ }
        |m: 2026-01-02
        |n: !!int "7"""".stripMargin
    assert(
      frontmatter(source).extensions == Map(
        "a" -> Structure.Value.Integer(12),
        "b" -> Structure.Value.Integer(-3),
        "c" -> Structure.Value.Integer(16),
        "d" -> Structure.Value.Integer(15),
        "e" -> Structure.Value.Decimal(1.5),
        "f" -> Structure.Value.Decimal(1000),
        "g" -> Structure.Value.Bool(true),
        "h" -> Structure.Value.Str("12"),
        "i" -> Structure.Value.Str("12"),
        "j" -> Structure.Value.Str("yes"),
        "k" -> Structure.Value.Record(Chunk("l" -> Structure.Value.Null)),
        "m" -> Structure.Value.Str("2026-01-02"),
        "n" -> Structure.Value.Integer(7)
      )
    )
  }
