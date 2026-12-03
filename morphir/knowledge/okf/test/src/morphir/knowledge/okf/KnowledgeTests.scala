package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

class KnowledgeTests extends Test[Any]:

  "BundleLabel" - {
    "accepts a name and a grouped name" in {
      assert(label("acme").value == "acme")
      assert(label("morphir/my notes").value == "morphir/my notes")
    }
    "rejects an empty segment, a colon and a line break" in {
      val rejected = Chunk("", "/", "a/", "/a", "a//b", "a:b", "a\nb", "a\rb")
      assert(rejected.map(BundleLabel.parse(_).failure) == rejected.map(text => Present(OkfError.InvalidLabel(text))))
    }
  }

  "StorePath" - {
    "is normalized" in {
      assert(store("kb/acme").value == "kb/acme")
      assert(store("/kb/./x/../acme/").value == "kb/acme")
      assert(store("") == StorePath.root)
      assert(store("/") == StorePath.root)
    }
    "does not climb above the store" in
      assert(StorePath.parse("kb/../../x").failure == Present(OkfError.InvalidStorePath("kb/../../x")))
    "encloses itself and the paths below it" in {
      assert(store("kb/acme").encloses(store("kb/acme")))
      assert(store("kb/acme").encloses(store("kb/acme/orders.md")))
      assert(!store("kb/acme").encloses(store("kb/acme2/orders.md")))
      assert(!store("kb/acme").encloses(store("kb")))
      assert(StorePath.root.encloses(store("kb")))
    }
  }

  "DocKey" - {
    "has a path that starts with /, whatever the caller writes" in {
      assert(key("acme", "orders.md") == key("acme", "/orders.md"))
      assert(key("acme", "orders.md").path == "/orders.md")
      assert(key("acme", "orders.md").show == "acme:/orders.md")
    }
    "sorts by label and then by path" in {
      val keys = List(key("b", "a.md"), key("a", "z.md"), key("a", "b.md"))
      assert(keys.sorted.map(_.show) == List("a:/b.md", "a:/z.md", "b:/a.md"))
    }
  }

  "Knowledge" - {
    "finds a document by its key" in {
      val found = runningExample.document(key("acme", "/orders.md"))
      assert(found.map(_.path) == Present("orders.md"))
      assert(runningExample.document(key("acme", "/missing.md")) == Absent)
      assert(runningExample.document(key("other", "/orders.md")) == Absent)
    }
    "finds indexes, logs and skipped files by key" in {
      val all = acme(
        "index.md"     -> "# Acme\n",
        "a/index.md"   -> "# A\n",
        "log.md"       -> "# Log\n",
        "README.md"    -> "# Read me\n",
        "a/concept.md" -> concept("type: Note")
      )
      assert(
        all.documents.map((placed, document) => placed.key(document).path) ==
          Chunk("/README.md", "/a/concept.md", "/a/index.md", "/index.md", "/log.md")
      )
      assert(all.documents.forall((placed, document) => all.document(placed.key(document)) == Present(document)))
      assert(all.concepts.map((_, concept) => concept.path) == Chunk("a/concept.md"))
    }
    "finds a bundle by label and by a store path inside it" in {
      assert(runningExample.bundle(label("shared")).map(_.root) == Present(store("kb/shared")))
      assert(runningExample.bundle(label("other")) == Absent)
      assert(runningExample.bundleAt(store("kb/shared/glossary.md")).map(_.label) == Present(label("shared")))
      assert(runningExample.bundleAt(store("kb/shared")).map(_.label) == Present(label("shared")))
      assert(runningExample.bundleAt(store("kb/other/x.md")) == Absent)
    }
    "rejects a duplicate label" in {
      val result = Knowledge(Chunk(placed("acme", "kb/a"), placed("shared", "kb/b"), placed("acme", "kb/c")))
      assert(result.failure == Present(OkfError.DuplicateLabel(label("acme"))))
    }
    "rejects a root inside another root, in either order" in {
      val outer    = placed("outer", "kb")
      val inner    = placed("inner", "kb/acme")
      val expected = OkfError.NestedRoots(label("outer"), label("inner"))
      assert(Knowledge(Chunk(outer, inner)).failure == Present(expected))
      assert(Knowledge(Chunk(inner, outer)).failure == Present(expected))
    }
    "rejects two bundles at one root" in
      assert(
        Knowledge(Chunk(placed("a", "kb"), placed("b", "kb"))).failure ==
          Present(OkfError.NestedRoots(label("a"), label("b")))
      )
    "accepts roots with a shared name prefix" in
      assert(Knowledge(Chunk(placed("a", "kb/acme"), placed("b", "kb/acme-2"))).isSuccess)
    "carries the invalid documents of its bundles, and the strays" in {
      val bundle = placed("acme", "kb/acme", "bad.md" -> "---\n- a\n---\n", "good.md" -> concept("type: Note"))
      val all    = get(Knowledge(Chunk(bundle), Chunk(store("kb/stray.md"))))
      assert(all.invalidDocuments.map((placed, document) => (placed.label, document.path)) ==
        Chunk((label("acme"), "bad.md")))
      assert(all.document(key("acme", "bad.md")) == Absent)
      assert(all.document(key("acme", "good.md")).isDefined)
      assert(all.strays == Chunk(store("kb/stray.md")))
    }
  }

  "Knowledge.pathOf" - {
    "gives the path of a document in the store" in {
      assert(runningExample.pathOf(key("acme", "/tables/orders.md")) == Present(store("kb/acme/tables/orders.md")))
      assert(runningExample.pathOf(key("other", "/orders.md")) == Absent)
    }
  }

  "Knowledge.withOthers" - {
    def linked(destination: String, others: OtherPaths): Edge =
      val all = acme("orders.md" -> concept("type: T", s"[x]($destination)")).withOthers(others)
      Graph.build(all).edges(0)

    val agents = OtherPaths(files = Set(store("AGENTS.md")))

    "makes a link to a named file an asset that is outside the bundle" in {
      val edge = linked("../../AGENTS.md", agents)
      assert(edge.target == Target.Asset(store("AGENTS.md")))
      assert(edge.escapes && !edge.isBroken)
    }
    "makes a link to a named directory, or to one above a named path, a directory" in {
      val docs = OtherPaths(directories = Set(store("docs/guide")))
      assert(linked("../../docs/guide/", docs).target == Target.Directory(store("docs/guide")))
      assert(linked("../../docs", docs).target == Target.Directory(store("docs")))
      val file = OtherPaths(files = Set(store("docs/a.md")))
      assert(linked("../../docs", file).target == Target.Directory(store("docs")))
    }
    "leaves a link to any other path broken" in {
      assert(linked("../../MISSING.md", agents).target == Target.Missing(Present(store("MISSING.md"))))
      assert(linked("../../AGENTS.md", OtherPaths.empty).isBroken)
    }
    "adds no document and no stray, and keeps the documents of a bundle" in {
      val others = OtherPaths(files = Set(store("AGENTS.md"), store("kb/acme/orders.md")))
      val all    = runningExample.withOthers(others)
      assert(all.documents == runningExample.documents)
      assert(all.strays.isEmpty)
      assert(Graph.build(all).edges == Graph.build(runningExample).edges)
    }
  }

  "Bundle.contains" - {
    "knows readable documents, unreadable ones and assets" in {
      val bundle = get(
        Bundle.parse("acme", Map("bad.md" -> "---\n- a\n---\n", "a/good.md" -> concept("type: Note")), Seq("x.png"))
      )
      assert(Chunk("bad.md", "/bad.md", "a/good.md", "/x.png").forall(bundle.contains))
      assert(!bundle.contains("/a"))
      assert(!bundle.contains("other.md"))
    }
  }
