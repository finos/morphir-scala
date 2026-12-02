package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

class RelatedTests extends Test[Any]:

  private val example = Graph.build(runningExample)

  private def in(path: String): DocKey = key("acme", path)

  private def depth(steps: Int): RelatedDepth = get(RelatedDepth.parse(steps))

  private def related(graph: Graph, start: DocKey, steps: Int, direction: LinkDirection): List[String] =
    graph.related(Chunk(start), depth(steps), direction).map(_.show).toList

  private def note(links: String*): String =
    concept("type: Note", links.map(link => s"[$link]($link)").mkString(" "))

  "RelatedDepth" - {
    "is 1 or more" in {
      assert(depth(3).steps == 3)
      assert(depth(1) == RelatedDepth.one)
      assert(RelatedDepth.parse(0).failure == Present(OkfError.InvalidDepth(0)))
      assert(RelatedDepth.parse(-1).failure.map(_.show) == Present("a depth is 1 or more, and -1 is not"))
    }
  }

  "Graph.related" - {
    "gives the start and the documents one step away" in
      assert(
        related(example, in("/orders.md"), 1, LinkDirection.Outgoing) == List("acme:/customers.md", "acme:/orders.md")
      )
    "crosses bundles" in
      assert(
        related(example, in("/orders.md"), 2, LinkDirection.Outgoing) ==
          List("acme:/customers.md", "acme:/orders.md", "shared:/glossary.md")
      )
    "follows each direction" in {
      val chain = Graph.build(acme("a.md" -> note("c.md"), "b.md" -> note("a.md"), "c.md" -> note()))
      assert(related(chain, in("/a.md"), 1, LinkDirection.Outgoing) == List("acme:/a.md", "acme:/c.md"))
      assert(related(chain, in("/a.md"), 1, LinkDirection.Incoming) == List("acme:/a.md", "acme:/b.md"))
      assert(related(chain, in("/a.md"), 1, LinkDirection.Both) == List("acme:/a.md", "acme:/b.md", "acme:/c.md"))
    }
    "follows path fields" in
      assert(related(example, in("/old.md"), 1, LinkDirection.Outgoing) == List("acme:/old.md", "acme:/orders.md"))
    "ends on a cycle and gives each document once" in {
      val cycle = Graph.build(acme("a.md" -> note("b.md"), "b.md" -> note("a.md", "b.md")))
      assert(related(cycle, in("/a.md"), 5, LinkDirection.Both) == List("acme:/a.md", "acme:/b.md"))
      assert(related(cycle, in("/a.md"), Int.MaxValue, LinkDirection.Both) == List("acme:/a.md", "acme:/b.md"))
    }
    "adds an index and a log, and does not follow their links" in {
      val hubs = Graph.build(
        acme(
          "index.md"   -> "* [A](a.md)\n* [X](x.md)\n",
          "g/index.md" -> "* [A](../a.md)\n* [Y](../y.md)\n",
          "log.md"     -> "## 2026-12-01\n* [A](a.md) and [Z](z.md)\n",
          "a.md"       -> note(),
          "x.md"       -> note(),
          "y.md"       -> note(),
          "z.md"       -> note()
        )
      )
      assert(
        related(hubs, in("/a.md"), 3, LinkDirection.Both) ==
          List("acme:/a.md", "acme:/g/index.md", "acme:/index.md", "acme:/log.md")
      )
      // The start is followed, whatever it is.
      assert(
        related(hubs, in("/index.md"), 1, LinkDirection.Outgoing) == List("acme:/a.md", "acme:/index.md", "acme:/x.md")
      )
    }
    "adds only documents" in {
      val all = get(
        Bundle.parse(
          "acme",
          Map("a.md" -> note("gone.md", "flow.png", "guides/", "#x", "https://example.com"), "guides/b.md" -> note()),
          Seq("flow.png")
        )
      )
      val graph = Graph.build(knowledge(Placed(label("acme"), store("kb/acme"), all)))
      assert(graph.outbound(in("/a.md")).length == 5)
      assert(related(graph, in("/a.md"), 2, LinkDirection.Both) == List("acme:/a.md"))
    }
  }

  "Graph.supersession" - {

    def deprecated(by: String): String = concept(s"type: T\nstatus: deprecated\nsuperseded_by: $by")

    def supersession(path: String, files: (String, String)*): Supersession =
      Graph.build(acme(files*)).supersession(in(path))

    "gives the direct replacement" in
      assert(example.supersession(in("/old.md")) == Supersession.Current(in("/orders.md")))
    "has no meaning for a concept that is not deprecated" in {
      val stable = "a.md" -> concept("type: T\nstatus: stable\nsuperseded_by: /orders.md")
      assert(supersession("/a.md", stable, "orders.md" -> note()) == Supersession.NotDeprecated)
      assert(example.supersession(in("/orders.md")) == Supersession.NotDeprecated)
      assert(example.supersession(in("/index.md")) == Supersession.NotDeprecated)
      assert(example.supersession(in("/none.md")) == Supersession.NotDeprecated)
    }
    "follows a chain to its end" in {
      val chain = Seq("a.md" -> deprecated("b.md"), "b.md" -> deprecated("c.md"))
      assert(supersession("/a.md", chain :+ ("c.md" -> note())*) == Supersession.Current(in("/c.md")))
      assert(
        supersession("/a.md", chain :+ ("c.md" -> concept("type: T\nstatus: deprecated"))*) ==
          Supersession.Current(in("/c.md"))
      )
    }
    "says that a deprecated concept names no replacement" in
      assert(supersession("/a.md", "a.md" -> concept("type: T\nstatus: deprecated")) == Supersession.NoReplacement)
    "reports a cycle" in {
      assert(
        supersession("/a.md", "a.md" -> deprecated("b.md"), "b.md" -> deprecated("a.md")) ==
          Supersession.Cycle(Chunk(in("/a.md"), in("/b.md")))
      )
      assert(supersession("/a.md", "a.md" -> deprecated("a.md")) == Supersession.Cycle(Chunk(in("/a.md"))))
    }
    "reports only the concepts of the cycle, when the chain starts outside it" in
      assert(
        supersession(
          "/a.md",
          "a.md" -> deprecated("b.md"),
          "b.md" -> deprecated("c.md"),
          "c.md" -> deprecated("b.md")
        ) ==
          Supersession.Cycle(Chunk(in("/b.md"), in("/c.md")))
      )
    "reports a path that is not a concept of the bundle" in {
      def broken(value: String) =
        supersession("/a.md", "a.md" -> deprecated("b.md"), "b.md" -> deprecated(value), "index.md" -> "# Index\n")
      assert(broken("missing.md") == Supersession.Broken(in("/b.md"), "/missing.md"))
      assert(broken("/index.md") == Supersession.Broken(in("/b.md"), "/index.md"))
      assert(broken("../shared/x.md") == Supersession.Broken(in("/b.md"), "../shared/x.md"))
      assert(broken("https://example.com") == Supersession.Broken(in("/b.md"), "https://example.com"))
    }
  }
