package morphir.knowledge.okf

import kyo.*
import kyo.test.*

class DocKindTests extends Test[Any]:

  private val typed = Frontmatter(`type` = Present("Playbook"))

  "DocKind.classify" - {
    "a typed file is a concept" in
      assert(DocKind.classify("guides/a.md", typed) == DocKind.Concept)
    "a file without a type, or with an empty one, is skipped" in {
      assert(DocKind.classify("README.md", Frontmatter.empty) == DocKind.Skipped)
      assert(DocKind.classify("a.md", Frontmatter(title = Present("A"))) == DocKind.Skipped)
      assert(DocKind.classify("a.md", Frontmatter(`type` = Present(""))) == DocKind.Skipped)
    }
    "a reserved file keeps its kind, whatever its frontmatter" in {
      Chunk(Frontmatter.empty, typed).foreach { frontmatter =>
        assert(DocKind.classify("index.md", frontmatter) == DocKind.RootIndex)
        assert(DocKind.classify("/index.md", frontmatter) == DocKind.RootIndex)
        assert(DocKind.classify("guides/index.md", frontmatter) == DocKind.SubIndex)
        assert(DocKind.classify("log.md", frontmatter) == DocKind.Log)
        assert(DocKind.classify("guides/log.md", frontmatter) == DocKind.Log)
      }
      assert(true)
    }
  }
