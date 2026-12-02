package morphir.knowledge.okf

import kyo.*
import kyo.test.*

class BundleTests extends Test[Any]:

  private val table = "---\ntype: Table\n---\n\nBody\n"

  private def parse(files: (String, String)*): Bundle = parseWith(Nil, files*)

  private def parseWith(assetPaths: Iterable[String], files: (String, String)*): Bundle =
    Bundle.parse("example", files.toMap, assetPaths) match
      case Result.Success(bundle) => bundle
      case other                  => throw IllegalStateException(s"expected a bundle, got $other")

  private def paths(documents: Chunk[Concept]): Chunk[String] = documents.map(_.path)

  "Bundle.parse" - {
    "loads index, logs, a nested index, and a concept from in-memory files" in {
      val bundle = parse(
        "index.md" ->
          """---
            |okf_version: "0.2"
            |title: Example
            |---
            |
            |# Example
            |""".stripMargin,
        "log.md" ->
          """# Log
            |
            |## 2026-08-15
            |* **Creation**: Added a concept.
            |""".stripMargin,
        "design/log.md" ->
          """# Design log
            |
            |## 2026-08-15
            |* **Update**: Nested log entry.
            |""".stripMargin,
        "design/index.md" ->
          """---
            |title: Design
            |---
            |
            |# Design
            |""".stripMargin,
        "design/note.md" ->
          """---
            |type: Design Note
            |title: A note
            |description: One sentence.
            |---
            |
            |Body
            |""".stripMargin
      )
      assert(bundle.slug == "example")
      assert(bundle.metadata.okfVersion == Present("0.2"))
      assert(bundle.index.map(_.kind) == Present(DocKind.RootIndex))
      assert(paths(bundle.logs) == Chunk("design/log.md", "log.md"))
      assert(paths(bundle.subIndexes) == Chunk("design/index.md"))
      assert(bundle.concepts.map(_.frontmatter.title) == Chunk(Present("A note")))
      assert(bundle.skipped.isEmpty)
      assert(bundle.assets.isEmpty)
      assert(bundle.invalid.isEmpty)
    }
    "reads the example bundle of the okf-consumption specification" in {
      val bundle = parseWith(
        Seq("diagram.png"),
        "index.md"  -> "# Acme\n",
        "orders.md" ->
          "---\ntype: Table\ntags: sales\nstale_after: 2026-09-23\nx-acme-owner: team:data\n---\n\nOrders\n",
        "old-orders.md" -> "---\ntype: Table\nstatus: deprecated\nsuperseded_by: orders.md\n---\n\nOld\n",
        "README.md"     -> "# Read me\n",
        ".drafts/x.md"  -> "---\ntype: Playbook\n---\n\nDraft\n"
      )
      assert(bundle.index.map(_.path) == Present("index.md"))
      assert(bundle.metadata == BundleMetadata.empty)
      assert(paths(bundle.concepts) == Chunk("old-orders.md", "orders.md"))
      assert(paths(bundle.skipped) == Chunk("README.md"))
      assert(bundle.assets == Chunk("diagram.png"))
      assert(bundle.invalid.isEmpty)
      assert(bundle.logs.isEmpty)
      assert(bundle.subIndexes.isEmpty)

      val oldOrders = bundle.concepts(0)
      assert(!oldOrders.isCurrent)
      assert(
        oldOrders.frontmatter.supersededBy.map(bundle.resolve(oldOrders.path, _)) ==
          Present(PathResolution.InBundle("/orders.md"))
      )
      val orders = bundle.concepts(1)
      assert(orders.frontmatter.tags == Chunk("sales"))
      assert(orders.frontmatter.extensions == Map("x-acme-owner" -> Structure.Value.Str("team:data")))
      assert(orders.isCurrent)
      assert(orders.isStale(Instant.parse("2026-09-23T00:00:00Z").getOrThrow))
    }
  }

  "the root index" - {
    "is optional" in {
      val bundle = parse("note.md" -> table, "guides/a.md" -> table)
      assert(bundle.index == Absent)
      assert(bundle.metadata == BundleMetadata.empty)
      assert(paths(bundle.concepts) == Chunk("guides/a.md", "note.md"))
    }
    "does not need an okf_version" in {
      val bundle = parse("index.md" -> "---\ntitle: Example\n---\n\n# Example\n", "note.md" -> table)
      assert(bundle.index.isDefined)
      assert(bundle.metadata == BundleMetadata(title = Present("Example")))
      assert(paths(bundle.concepts) == Chunk("note.md"))
    }
    "can declare a version that the library does not know" in
      assert(
        parse("index.md" -> "---\nokf_version: \"0.9\"\n---\n").metadata.okfVersion == Present("0.9")
      )
    "gives the bundle metadata" in {
      val source =
        """---
          |okf_version: "0.3"
          |title: Acme retail analytics
          |description: Tables and metrics for Acme retail.
          |license: CC-BY-4.0
          |---
          |
          |# Acme
          |""".stripMargin
      assert(
        parse("index.md" -> source).metadata == BundleMetadata(
          okfVersion = Present("0.3"),
          title = Present("Acme retail analytics"),
          description = Present("Tables and metrics for Acme retail."),
          license = Present("CC-BY-4.0")
        )
      )
    }
    "is the only source of bundle metadata" in {
      val bundle = parse("guides/index.md" -> "---\nokf_version: \"0.3\"\n---\n", "a.md" -> table)
      assert(bundle.index == Absent)
      assert(bundle.metadata == BundleMetadata.empty)
    }
  }

  "classification" - {
    "a file without a non-empty type is skipped" in {
      val bundle = parse(
        "README.md"  -> "# Read me\n",
        "titled.md"  -> "---\ntitle: No type\n---\n\nBody\n",
        "untyped.md" -> "---\ntype: \"\"\n---\n\nBody\n",
        "note.md"    -> table
      )
      assert(paths(bundle.skipped) == Chunk("README.md", "titled.md", "untyped.md"))
      assert(bundle.skipped.forall(_.kind == DocKind.Skipped))
      assert(paths(bundle.concepts) == Chunk("note.md"))
    }
    "a typed log is a log" in {
      val bundle = parse("guides/log.md" -> "---\ntype: Playbook\n---\n\n# Log\n")
      assert(paths(bundle.logs) == Chunk("guides/log.md"))
      assert(bundle.concepts.isEmpty)
    }
    "a dot-path is not part of the bundle" in {
      val bundle = parseWith(
        Seq(".git/config", "images/.cache/a.png", ".DS_Store"),
        ".drafts/x.md"  -> "---\ntype: Playbook\n---\n",
        "guides/.x.md"  -> table,
        ".notes.txt"    -> "text",
        ".bad/index.md" -> "---\n- a\n---\n"
      )
      assert(bundle == Bundle("example"))
    }
    "a file whose name does not end in .md is an asset" in {
      val bundle = parseWith(
        Seq("images/diagram.png", "query.sql", "other.md"),
        "query.sql"  -> "select 1",
        "a.markdown" -> "# Not a concept\n",
        "note.md"    -> table
      )
      assert(bundle.assets == Chunk("a.markdown", "images/diagram.png", "query.sql"))
      assert(paths(bundle.concepts) == Chunk("note.md"))
    }
  }

  "an invalid document" - {
    "does not hide the others" in {
      val bundle = parse("notes.md" -> "---\n- a\n- b\n---\n\nBody\n", "orders.md" -> table)
      assert(bundle.invalid.map(_.path) == Chunk("notes.md"))
      bundle.invalid(0).error match
        case OkfError.InvalidFrontmatter(_, path, _) => assert(path == Present("notes.md"))
        case _                                       => assert(false)
      assert(paths(bundle.concepts) == Chunk("orders.md"))
      assert(bundle.skipped.isEmpty)
    }
    "can be one whose Markdown does not parse" in {
      // One character more than the 16 MiB that the Markdown parser accepts.
      val bundle = parse("big.md" -> "x" * (16 * 1024 * 1024 + 1), "orders.md" -> table)
      assert(bundle.invalid.map(_.path) == Chunk("big.md"))
      bundle.invalid(0).error match
        case OkfError.Markdown(_) => assert(true)
        case _                    => assert(false)
      assert(paths(bundle.concepts) == Chunk("orders.md"))
    }
    "can be the root index" in {
      val bundle = parse("index.md" -> "---\n- a\n---\n\n# Index\n", "orders.md" -> table)
      assert(bundle.invalid.map(_.path) == Chunk("index.md"))
      assert(bundle.index == Absent)
      assert(bundle.metadata == BundleMetadata.empty)
      assert(paths(bundle.concepts) == Chunk("orders.md"))
    }
  }

  "Bundle.resolve" - {
    def bundle(index: String) =
      parseWith(
        Seq("queries/new.sql"),
        "index.md"       -> index,
        "guides/a.md"    -> table,
        "metrics/new.md" -> table,
        "metrics/bad.md" -> "---\n- a\n---\n"
      )

    "uses the root fallback in a v0.2 bundle and in one without a version" in {
      Chunk("---\nokf_version: \"0.2\"\n---\n", "# Index\n").foreach { index =>
        assert(
          bundle(index).resolve("guides/a.md", "metrics/new.md") == PathResolution.RootFallback("/metrics/new.md")
        )
      }
      assert(true)
    }
    "has no root fallback in a v0.3 bundle" in
      assert(
        bundle("---\nokf_version: \"0.3\"\n---\n").resolve("guides/a.md", "metrics/new.md") ==
          PathResolution.InBundle("/guides/metrics/new.md")
      )
    "finds assets and invalid documents" in {
      val v02 = bundle("# Index\n")
      assert(v02.resolve("guides/a.md", "queries/new.sql") == PathResolution.RootFallback("/queries/new.sql"))
      assert(v02.resolve("guides/a.md", "metrics/bad.md") == PathResolution.RootFallback("/metrics/bad.md"))
    }
  }
