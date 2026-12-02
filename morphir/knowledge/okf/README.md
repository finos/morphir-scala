# morphir-knowledge-okf

A published library that reads [Open Knowledge Format](https://github.com/open-knowledge-format/open-knowledge-format)
bundles as a v0.3 consumer. `Concept.parse` reads a whole document through `morphir-langkit-markdown` under
`Okf.markdownProfile`, the dialect of OKF §4.2: CommonMark, GFM tables, footnotes and a YAML frontmatter fence. It then
decodes the raw block the parser hands back; okf owns the decoding, not the split. `Bundle.parse` loads an in-memory map of bundle-relative paths. GitHub ingest maps issues, pull requests, and
discussions from `morphir-connector-github` onto concepts.

`Bundle.parse` sorts the files by the rules of OKF §3:

| File | Where it goes |
| --- | --- |
| `index.md` at the root | `index`, and its frontmatter gives `metadata`. Both are optional. |
| `index.md` in a directory | `subIndexes` |
| `log.md` | `logs` |
| Another `.md` file with a non-empty `type` | `concepts` |
| Another `.md` file, such as `README.md` | `skipped` |
| A `.md` file whose frontmatter is not a YAML mapping, or whose Markdown does not parse | `invalid`, with its error |
| A file whose name does not end in `.md` | `assets` |
| A file under a path segment that starts with `.` | Nowhere. It is not part of the bundle. |

Frontmatter is read leniently, as §11.2 requires. A null, an empty string and an empty list are absent, and one item is
a list with one item. `Frontmatter.extensions` holds every top-level key that the library does not model, and
`Concept.warnings` lists the values that do not have the shape OKF defines. `Bundle.resolve` resolves a path field such
as `superseded_by`.

A footnote whose label is the `id` of a `sources` entry cites that source (§5.1). `Concept.citations` lists every
footnote reference with its line and the source it names, and `Concept.citedSources` lists each cited source once.

The kb skill (`.claude/skills/kb`) does not use this library. It has its own SnakeYAML-backed model. This module decodes
frontmatter with Kyo's `kyo-schema` and `kyo-schema-yaml`.

The sibling `morphir/knowledge/logic` module provides MicroKanren-style logic programming and is unrelated to OKF.

## Artifact

`org.finos.morphir::morphir-knowledge-okf` — JVM, Scala.js, and Scala Native.

```scala
import kyo.*
import morphir.knowledge.okf.*

val files = Map(
  "orders.md"     -> "---\ntype: Table\ntags: sales\n---\n\nOrders.\n",
  "old-orders.md" -> "---\ntype: Table\nstatus: deprecated\nsuperseded_by: orders.md\n---\n\nOld orders.\n",
  "README.md"     -> "# Read me\n"
)

Bundle.parse("acme", files).map { bundle =>
  bundle.concepts.filter(_.isCurrent).map(_.path) // Chunk("orders.md")
}
```
