package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.YamlDocText

class LifecycleTests extends Test[Any]:

  private def concept(frontmatter: String): Concept =
    Concept.parse("note.md", s"---\n$frontmatter\n---\n\nBody\n") match
      case Result.Success(value) => value
      case other                 => throw IllegalStateException(s"expected a concept, got $other")

  private def instant(text: String): Instant = Instant.parse(text).getOrThrow

  private def staleAfter(value: String): Maybe[StaleAfter] =
    concept(s"type: Table\nstale_after: $value").frontmatter.staleAfter

  "status" - {
    "the defined values" in {
      assert(concept("type: T\nstatus: draft").effectiveStatus == Status.Draft)
      assert(concept("type: T\nstatus: stable").effectiveStatus == Status.Stable)
      assert(concept("type: T\nstatus: deprecated").effectiveStatus == Status.Deprecated)
    }
    "an unknown value is kept and is not current" in {
      val read = concept("type: T\nstatus: partial")
      assert(read.frontmatter.status == Present(Status.Other("partial")))
      assert(read.effectiveStatus.raw == "partial")
      assert(!read.isCurrent)
    }
    "the vocabulary is case-sensitive" in
      assert(concept("type: T\nstatus: Stable").effectiveStatus == Status.Other("Stable"))
    "an absent or empty value is stable and current" in {
      Chunk("type: T", "type: T\nstatus:", "type: T\nstatus: \"\"").foreach { source =>
        val read = concept(source)
        assert(read.frontmatter.status == Absent)
        assert(read.effectiveStatus == Status.Stable)
        assert(read.isCurrent)
      }
      assert(true)
    }
    "draft and deprecated are not current" in {
      assert(!concept("type: T\nstatus: draft").isCurrent)
      assert(!concept("type: T\nstatus: deprecated").isCurrent)
    }
    "a list is not read as stable" in {
      val read = concept("type: T\nstatus: [draft, stable]")
      assert(read.effectiveStatus == Status.Other("[draft, stable]"))
      assert(read.warnings == Chunk(OkfWarning.UnexpectedShape("status")))
    }
  }

  "stale_after" - {
    "a date is the start of that day in UTC" in {
      val read = concept("type: T\nstale_after: 2026-09-23")
      assert(read.frontmatter.staleAfter == Present(StaleAfter.At(instant("2026-09-23T00:00:00Z"))))
      assert(!read.isStale(instant("2026-09-22T23:59:59.999Z")))
      assert(read.isStale(instant("2026-09-23T00:00:00Z")))
      assert(read.isStale(instant("2026-09-24T00:00:00Z")))
    }
    "a quoted date-time with an offset is that instant" in {
      val read = concept("type: T\nstale_after: \"2026-09-23T12:00:00+02:00\"")
      assert(read.frontmatter.staleAfter == Present(StaleAfter.At(instant("2026-09-23T10:00:00Z"))))
      assert(!read.isStale(instant("2026-09-23T09:59:59Z")))
      assert(read.isStale(instant("2026-09-23T10:00:00Z")))
    }
    "an unquoted date-time is the same as a quoted one" in
      assert(staleAfter("2026-09-23T12:00:00Z") == Present(StaleAfter.At(instant("2026-09-23T12:00:00Z"))))
    "offsets, fractions and lower case follow RFC 3339" in {
      assert(staleAfter("2026-01-01T00:30:00+01:00") == Present(StaleAfter.At(instant("2025-12-31T23:30:00Z"))))
      assert(staleAfter("2026-12-31T23:30:00-05:30") == Present(StaleAfter.At(instant("2027-01-01T05:00:00Z"))))
      assert(staleAfter("2026-09-23t12:00:00.25z") == Present(StaleAfter.At(instant("2026-09-23T12:00:00.250Z"))))
      assert(staleAfter("1969-12-31") == Present(StaleAfter.At(instant("1969-12-31T00:00:00Z"))))
      assert(staleAfter("2028-02-29") == Present(StaleAfter.At(instant("2028-02-29T00:00:00Z"))))
    }
    "a malformed value is kept and is not fresh" in {
      val read = concept("type: T\nstale_after: next quarter")
      assert(read.frontmatter.staleAfter == Present(StaleAfter.Malformed("next quarter")))
      assert(read.isStale(Instant.Min))
    }
    "a date-time without an offset is malformed" in
      assert(staleAfter("2026-09-23T12:00:00") == Present(StaleAfter.Malformed("2026-09-23T12:00:00")))
    "other ISO 8601 forms and impossible dates are malformed" in {
      Chunk(
        "2026-9-23",
        "2026",
        "20260923",
        "2026-09-23T12:00Z",
        "2026-09-23 12:00:00Z",
        "2026-09-23T12:00:00+0200",
        "2026-13-01",
        "2026-02-29",
        "2026-09-23T24:00:00Z",
        "2026-09-23T12:60:00Z",
        "2026-09-23T12:00:00+24:00",
        "2026-09-23T12:00:00+02:60"
      ).foreach(value => assert(staleAfter(value) == Present(StaleAfter.Malformed(value))))
      assert(true)
    }
    "a list is malformed, not absent" in {
      val read = concept("type: T\nstale_after: [2026-09-23]")
      assert(read.frontmatter.staleAfter == Present(StaleAfter.Malformed("[2026-09-23]")))
      assert(read.isStale(Instant.Min))
    }
    "an absent or empty value is never stale" in {
      assert(!concept("type: T").isStale(Instant.Max))
      assert(!concept("type: T\nstale_after:").isStale(Instant.Max))
    }
  }

  "superseded_by is one path, as written" in {
    val read = concept("type: T\nstatus: deprecated\nsuperseded_by: gross-margin.md")
    assert(read.frontmatter.supersededBy == Present("gross-margin.md"))
    assert(read.frontmatter.extensions.isEmpty)
  }

  "the raw frontmatter text stays available" in {
    val read = concept("type: T # a comment\nx-acme: 1")
    assert(read.frontmatterText.map(_.unwrap.trim) == Present("type: T # a comment\nx-acme: 1"))
    assert(Concept.parse("note.md", "# Title\n").map(_.frontmatterText) == Result.succeed(Maybe.empty[YamlDocText]))
  }
