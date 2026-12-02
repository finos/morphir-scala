package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*
import morphir.knowledge.okf.internal.LinkTargets

class LinkTests extends Test[Any]:

  private def document(path: String, source: String): Concept = get(Concept.parse(path, source))

  private def links(body: String): Chunk[Link] = document("note.md", body).links

  private def destinations(body: String): Chunk[String] = links(body).map(_.destination)

  "Concept.links" - {
    "reads inline, reference-style and automatic links, in document order" in {
      val found =
        links("[Inline *link*](a.md \"Title\") and [by reference][b].\n\n<https://example.com>\n\n[b]: /b.md\n")
      assert(
        found == Chunk(
          Link("Inline link", "a.md", Present(1)),
          Link("by reference", "/b.md", Present(1)),
          Link("https://example.com", "https://example.com", Present(3))
        )
      )
    }
    "counts the lines of the file, frontmatter included" in {
      val source =
        """---
          |type: Table
          |title: Orders
          |---
          |
          |First.
          |[Customers](customers.md)
          |""".stripMargin
      // The frontmatter is 4 lines, and the link is on line 3 of the body.
      assert(document("orders.md", source).links == Chunk(Link("Customers", "customers.md", Present(7))))
    }
    "reads links in headings, lists and quotes" in
      assert(destinations("# [a](a.md)\n\n* x\n  1. [b](b.md)\n\n> [c](c.md)\n") == Chunk("a.md", "b.md", "c.md"))
    "leaves out links in code" in {
      assert(destinations("`[x](y.md)`").isEmpty)
      assert(destinations("```\n[x](y.md)\n```\n\n    [x](y.md)\n").isEmpty)
    }
    "leaves out images, and keeps a link around one" in {
      assert(destinations("![Diagram](flow.png)").isEmpty)
      assert(links("[![Diagram](flow.png)](flow.md)") == Chunk(Link("Diagram", "flow.md", Present(1))))
    }
  }

  "LinkKind" - {
    "follows from the destination" in {
      val kinds =
        Chunk("https://example.com", "mailto:a@example.com", "#schema", "/tables/a.md", "../a.md", "a:b.md", "")
      assert(
        kinds.map(Link("", _).kind) == Chunk(
          LinkKind.External,
          LinkKind.External,
          LinkKind.Anchor,
          LinkKind.BundleRooted,
          LinkKind.Relative,
          LinkKind.External,
          LinkKind.Relative
        )
      )
    }
  }

  "Concept.lineOfKey" - {
    "is the line of a top-level frontmatter key in the file" in {
      val note = document("note.md", "---\ntype: Table\ntags:\n  - title: nested\n\"title\": Orders\n---\n\nBody\n")
      assert(note.lineOfKey("type") == Present(2))
      assert(note.lineOfKey("tags") == Present(3))
      assert(note.lineOfKey("title") == Present(5))
      assert(note.lineOfKey("status") == Absent)
    }
    "is right after values over several lines" in {
      val note = document(
        "note.md",
        """---
          |type: Table
          |description: >
          |  Folded
          |
          |  text.
          |sources: [a,
          |  b]
          |# A comment
          |status: draft
          |---
          |""".stripMargin
      )
      assert(note.lineOfKey("description") == Present(3))
      assert(note.lineOfKey("sources") == Present(7))
      assert(note.lineOfKey("status") == Present(10))
    }
    "is right with CRLF line endings and with characters outside ASCII" in {
      assert(document("a.md", "---\r\ntype: Table\r\ntitle: Orders\r\n---\r\n").lineOfKey("title") == Present(3))
      assert(document("a.md", "---\ntype: \ud83d\ude80 é\ntitle: Orders\n---\n").lineOfKey("title") == Present(3))
    }
    "is absent, and not wrong, when the frontmatter is one flow mapping" in
      assert(document("a.md", "---\n{ type: Table,\n  title: Orders }\n---\n").lineOfKey("title") == Absent)
    "is the line of the value that counts when a key is there twice" in
      assert(document("a.md", "---\ntype: A\ntitle: x\ntype: B\n---\n").lineOfKey("type") == Present(4))
    "is absent without frontmatter" in
      assert(document("a.md", "type: Table\n").lineOfKey("type") == Absent)
  }

  "LinkTargets" - {

    val all = get(
      Knowledge(
        Chunk(
          Placed(
            label("acme"),
            store("kb/acme"),
            get(
              Bundle.parse(
                "acme",
                Map(
                  "index.md"         -> "# Acme\n",
                  "orders.md"        -> concept("type: Table"),
                  "my notes.md"      -> concept("type: Note"),
                  "bad.md"           -> "---\n- a\n---\n",
                  "guides/a.md"      -> concept("type: Guide"),
                  "guides/orders.md" -> concept("type: Guide")
                ),
                Seq("images/flow.png")
              )
            )
          ),
          placed("shared", "kb/shared", "glossary.md" -> concept("type: Glossary"))
        ),
        Chunk(store("kb/stray.md"))
      )
    )
    val targets = LinkTargets(all)

    def resolve(from: String, destination: String): (Target, Boolean) =
      val bundle   = found(all.bundle(label("acme")))
      val resolved = targets.resolve(bundle, found(bundle.bundle.document(from)), Link("", destination))
      (resolved.target, resolved.escapes)

    def inAcme(path: String): (Target, Boolean) = (Target.Document(key("acme", path)), false)

    "resolves a relative destination from the directory of its file, without the fragment" in {
      assert(resolve("guides/a.md", "../orders.md#totals") == inAcme("/orders.md"))
      assert(resolve("guides/a.md", "orders.md?plain=1") == inAcme("/guides/orders.md"))
      assert(resolve("guides/a.md", "./orders.md") == inAcme("/guides/orders.md"))
    }
    "resolves a bundle-rooted destination from the bundle root" in
      assert(resolve("guides/a.md", "/orders.md") == inAcme("/orders.md"))
    "percent-decodes the path" in {
      assert(resolve("guides/a.md", "/my%20notes.md") == inAcme("/my notes.md"))
      assert(resolve("guides/a.md", "/a%252Fb.md") == (Target.Missing(Present(store("kb/acme/a%2Fb.md"))), false))
    }
    "has no bundle-root fallback for links, whatever the version of the bundle" in
      assert(
        resolve("guides/a.md", "my%20notes.md") == (Target.Missing(Present(store("kb/acme/guides/my notes.md"))), false)
      )
    "keeps an external destination and an anchor" in {
      assert(resolve("orders.md", "https://example.com/a?b#c") == (Target.External("https://example.com/a?b#c"), false))
      assert(resolve("orders.md", "#totals") == (Target.Anchor("totals"), false))
    }
    "finds assets, strays and unreadable documents" in {
      assert(resolve("orders.md", "images/flow.png") == (Target.Asset(store("kb/acme/images/flow.png")), false))
      assert(resolve("orders.md", "../stray.md") == (Target.Asset(store("kb/stray.md")), true))
      assert(resolve("orders.md", "bad.md") == inAcme("/bad.md"))
    }
    "finds directories" in {
      assert(resolve("orders.md", "guides/") == (Target.Directory(store("kb/acme/guides")), false))
      assert(resolve("guides/a.md", "/") == (Target.Directory(store("kb/acme")), false))
      assert(resolve("guides/a.md", "../../shared") == (Target.Directory(store("kb/shared")), true))
      assert(resolve("orders.md", "..") == (Target.Directory(store("kb")), true))
    }
    "marks an escape and does not move it back into the bundle" in {
      assert(resolve("orders.md", "../shared/glossary.md") == (Target.Document(key("shared", "/glossary.md")), true))
      assert(resolve("orders.md", "/../shared/glossary.md") == (Target.Document(key("shared", "/glossary.md")), true))
      assert(resolve("orders.md", "../orders.md") == (Target.Missing(Present(store("kb/orders.md"))), true))
      assert(resolve("orders.md", "../acme/orders.md") == (Target.Document(key("acme", "/orders.md")), true))
    }
    "has no path for a destination that names no file of the store" in {
      assert(resolve("orders.md", "../../../x.md") == (Target.Missing(Absent), true))
      assert(resolve("orders.md", "") == (Target.Missing(Absent), false))
    }
  }
