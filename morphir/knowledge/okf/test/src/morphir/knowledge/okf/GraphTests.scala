package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

class GraphTests extends Test[Any]:

  private val graph = Graph.build(runningExample)

  private def in(path: String): DocKey = key("acme", path)

  private def targets(edges: Chunk[Edge]): Chunk[Target] = edges.map(_.target)

  private def sources(edges: Chunk[Edge]): Chunk[String] = edges.map(_.from.path)

  private def pathFieldEdges(graph: Graph): Chunk[Edge] = graph.edges.filter {
    _.kind match
      case EdgeKind.PathField(_) => true
      case _                     => false
  }

  "Graph.build" - {
    "gives the outbound links and the backlinks of a document" in {
      assert(
        graph.outbound(in("/orders.md")) == Chunk(
          Edge(
            in("/orders.md"),
            EdgeKind.BodyLink,
            Link("Customers", "customers.md", Present(6)),
            Target.Document(in("/customers.md"))
          ),
          Edge(
            in("/orders.md"),
            EdgeKind.BodyLink,
            Link("missing", "/missing.md", Present(6)),
            Target.Missing(Present(store("kb/acme/missing.md")))
          )
        )
      )
      assert(
        graph.backlinks(in("/orders.md")).map(edge => (edge.from.path, edge.kind)) ==
          Chunk(("/index.md", EdgeKind.BodyLink), ("/old.md", EdgeKind.PathField("superseded_by")))
      )
      assert(graph.outbound(in("/notes.md")).isEmpty)
      assert(graph.backlinks(in("/notes.md")).isEmpty)
    }
    "keeps a link to another bundle, marked as an escape" in {
      val edge = graph.outbound(in("/customers.md"))
      assert(targets(edge) == Chunk(Target.Document(key("shared", "/glossary.md"))))
      assert(edge.map(_.escapes) == Chunk(true))
      assert(sources(graph.backlinks(key("shared", "/glossary.md"))) == Chunk("/customers.md"))
    }
    "records how a path field resolved and its line" in {
      val edge = graph.outbound(in("/old.md"))
      assert(edge.map(_.resolution) == Chunk(Present(PathResolution.InBundle("/orders.md"))))
      assert(edge.map(_.link) == Chunk(Link("superseded_by", "orders.md", Present(5))))
      assert(edge.map(_.line) == Chunk(Present(5)))
    }
  }

  "path fields" - {
    "give an edge for resource, sources and superseded_by" in {
      val fields = "type: T\nresource: b.md\nsources:\n  - resource: /c.md#x\n  - resource: a.md\nsuperseded_by: ./b.md"
      val found  = pathFieldEdges(
        Graph.build(acme("a.md" -> concept(fields), "b.md" -> concept("type: T"), "c.md" -> concept("type: T")))
      )
      assert(
        found.map(edge => (edge.kind, edge.target, edge.line)) == Chunk(
          (EdgeKind.PathField("resource"), Target.Document(in("/b.md")), Present(3)),
          (EdgeKind.PathField("sources.resource"), Target.Document(in("/c.md")), Present(4)),
          (EdgeKind.PathField("sources.resource"), Target.Document(in("/a.md")), Present(4)),
          (EdgeKind.PathField("superseded_by"), Target.Document(in("/b.md")), Present(7))
        )
      )
    }
    "give no edge to anything but a concept of the same bundle" in {
      val values = Chunk(
        "/index.md",
        "guides/index.md",
        "/log.md",
        "/README.md",
        "/query.sql",
        "/missing.md",
        "/bad.md",
        "../shared/glossary.md",
        "https://example.com"
      )
      val others = Map(
        "index.md"        -> "# Index\n",
        "guides/index.md" -> "# Guides\n",
        "log.md"          -> "# Log\n",
        "README.md"       -> "# Read me\n",
        "query.sql"       -> "select 1",
        "bad.md"          -> "---\n- a\n---\n"
      )
      val shared = placed("shared", "kb/shared", "glossary.md" -> concept("type: Glossary"))
      val found  = values.map { value =>
        val files = others.updated("a.md", concept(s"type: T\nstatus: deprecated\nsuperseded_by: $value"))
        pathFieldEdges(Graph.build(knowledge(placed("acme", "kb/acme", files.toSeq*), shared)))
      }
      assert(found.forall(_.isEmpty))
    }
    "give no edge for a source that is a description" in {
      val source = concept("type: T\nsources:\n  - resource: my notes.md\n  - resource: /my notes.md")
      val found  = pathFieldEdges(Graph.build(acme("a.md" -> source, "my notes.md" -> concept("type: T"))))
      assert(found.map(_.link.destination) == Chunk("/my notes.md"))
    }
    "give no edge from a document that is not a concept" in
      assert(
        pathFieldEdges(
          Graph.build(acme("README.md" -> "---\nsuperseded_by: a.md\n---\n", "a.md" -> concept("type: T")))
        ).isEmpty
      )
    "mark the root fallback of a v0.2 bundle" in {
      def found(version: String) = pathFieldEdges(
        Graph.build(
          acme(
            "index.md"       -> s"---\nokf_version: \"$version\"\n---\n",
            "guides/a.md"    -> concept("type: T\nstatus: deprecated\nsuperseded_by: metrics/new.md"),
            "metrics/new.md" -> concept("type: T")
          )
        )
      )
      assert(
        found("0.2").map(edge => (edge.from.path, edge.target, edge.resolution)) == Chunk(
          (
            "/guides/a.md",
            Target.Document(in("/metrics/new.md")),
            Present(PathResolution.RootFallback("/metrics/new.md"))
          )
        )
      )
      assert(found("0.3").isEmpty)
    }
  }

  "profile relations" - {

    final class Related(val name: String, links: PartialFunction[String, Chunk[Link]]) extends Profile:
      override def relations(bundle: Placed, document: Concept): Chunk[Link] =
        links.applyOrElse(document.path, (_: String) => Chunk.empty)

    "are edges of the kind Relation" in {
      val profile = Related("plans", { case "notes.md" => Chunk(Link("plan", "/orders.md"), Link("plan", "gone.md")) })
      val built   = Graph.build(runningExample, Chunk(profile))
      assert(
        built.outbound(in("/notes.md")).map(edge => (edge.kind, edge.target, edge.line)) == Chunk(
          (EdgeKind.Relation("plans"), Target.Document(in("/orders.md")), Absent),
          (EdgeKind.Relation("plans"), Target.Missing(Present(store("kb/acme/gone.md"))), Absent)
        )
      )
      assert(sources(built.backlinks(in("/orders.md"))) == Chunk("/index.md", "/notes.md", "/old.md"))
      assert(built.profileFailures.isEmpty)
    }
    "that fail drop the links for that document only, with one failure" in {
      val profile = Related(
        "plans",
        {
          case "notes.md"     => Chunk(Link("plan", "/orders.md"))
          case "customers.md" => throw IllegalStateException("no plan")
          case "old.md"       => throw IllegalStateException("no plan either")
        }
      )
      val built = Graph.build(runningExample, Chunk(profile))
      assert(built.edges.count(_.kind == EdgeKind.Relation("plans")) == 1)
      assert(built.edges.length == graph.edges.length + 1)
      assert(
        built.profileFailures ==
          Chunk(ProfileFailure("plans", ProfileHook.Relations, "for `acme:/customers.md`: no plan"))
      )
    }
  }

  "broken links" - {
    "stay in the graph" in {
      assert(graph.broken.map(edge => (edge.from, edge.link.destination)) == Chunk((in("/orders.md"), "/missing.md")))
      assert(graph.broken.forall(_.isBroken))
    }
    "are found by the path that is missing" in {
      val built = Graph.build(
        acme(
          "b.md" -> concept("type: T", "[a](/gone.md) [b](gone.md)"),
          "a.md" -> concept("type: T", "[a](/gone.md)"),
          "c.md" -> concept("type: T", "[a](a.md)")
        )
      )
      assert(built.brokenLinksTo(store("kb/acme/gone.md")) == Chunk(in("/a.md"), in("/b.md")))
      assert(built.brokenLinksTo(store("kb/acme/a.md")).isEmpty)
    }
  }

  "orphans" - {
    "with index links counted" in
      assert(graph.orphans(countIndexLinks = true) == Chunk(in("/notes.md"), in("/old.md")))
    "without index links" in {
      assert(!graph.orphans(countIndexLinks = false).contains(in("/orders.md")))
      val listed = Graph.build(acme("index.md" -> "* [A](a.md)\n", "a.md" -> concept("type: T")))
      assert(listed.orphans(countIndexLinks = false) == Chunk(in("/a.md")))
      assert(listed.orphans(countIndexLinks = true).isEmpty)
    }
    "include a concept that only links to itself" in {
      val self = Graph.build(acme("self.md" -> concept("type: T", "[self](self.md)")))
      assert(self.orphans(countIndexLinks = true) == Chunk(in("/self.md")))
      assert(self.backlinks(in("/self.md")).length == 1)
    }
    "are concepts only" in
      assert(Graph.build(acme("README.md" -> "# Read me\n")).orphans(countIndexLinks = true).isEmpty)
  }
