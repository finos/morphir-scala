package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.okf.*

/** The scenarios of the knowledge-hosting specification about a new id for a record. */
class RecordEditorTests extends Test[Any]:

  private type Plan[A] = A < (Abort[HostingException | RecordEditException] & Async)

  private val mirrors: MirrorPolicy = MirrorPolicy(Chunk(store("kb/bundles/spec/upstream")), Set(rule("link-broken")))

  private val workIndex: String =
    """---
      |okf_version: "0.3"
      |intent: true
      |record_prefixes:
      |  KB: The tool
      |  UI: Screens
      |---
      |
      |# Work
      |
      |* [Host](0036-local-host.md) - Text.
      |""".stripMargin

  private def document(`type`: String, keys: Seq[String], body: String): String =
    concept((Seq(s"type: ${`type`}", "title: X", "description: Text.") ++ keys).mkString("\n"), body)

  private def intent(keys: String*)(body: String = "Body."): String =
    document("Intent", Seq("state: Backlog", "kind: feature") ++ keys, body)

  private def decision(keys: String*)(body: String = "Body."): String = document("Decision Record", keys, body)

  private def note(keys: String*)(body: String): String = document("Design Note", keys, body)

  private val base: Map[String, String] = Map(
    "work/index.md"           -> workIndex,
    "work/0001-a.md"          -> intent()(),
    "work/0036-local-host.md" -> intent()("# 0036: Local host\n\nText of 0036."),
    "spec/index.md"           -> "---\nokf_version: \"0.3\"\nrecord_prefixes: {KB: The tool}\n---\n\n# Spec\n"
  )

  private def files(more: Map[String, String]): Map[String, String] = (base ++ more).map((path, text) =>
    (s"kb/bundles/$path", text)
  )

  private def key(text: String): DocKey =
    val (label, path) = (text.takeWhile(_ != ':'), text.dropWhile(_ != ':').drop(1))
    DocKey(get(BundleLabel.parse(label)), path)

  private def next(prefix: String): NewId = NewId.Next(Present(get(IdPrefix.parse(prefix))))

  private def exactly(text: String): NewId =
    NewId.Exactly(RecordProfile.intents.readId(text).getOrElse(throw IllegalArgumentException(text)))

  private val checks: Chunk[CheckPlan] =
    Chunk(CheckPlan(rules(RecordProfile(Set(RecordType.Decision), mirrors)), mirrors))

  private def planned(
      more: Map[String, String] = Map.empty,
      record: String = "work:/0036-local-host.md",
      id: NewId = next("UI"),
      checks: Chunk[CheckPlan] = checks
  ): Plan[NewIdPlan] =
    Env.run(memory(files(more)))(RecordEditor.live).map(_.planNewId(NewIdRequest(key(record), id, mirrors, checks)))

  private def refused(
      more: Map[String, String] = Map.empty,
      record: String = "work:/0036-local-host.md",
      id: NewId = next("UI"),
      checks: Chunk[CheckPlan] = Chunk.empty
  ): RecordEditException < (Abort[HostingException] & Async) =
    Abort.run[RecordEditException](planned(more, record, id, checks)).map {
      case Result.Failure(error) => error
      case other                 => throw IllegalStateException(s"expected a refusal, got $other")
    }

  private def written(plan: NewIdPlan, path: String): String =
    plan.edits.writes.getOrElse(store(s"kb/bundles/$path"), throw IllegalStateException(s"$path does not change"))

  /** The text of a design note after the record got the id `UI-0001`. */
  private def after(text: String, more: (String, String)*): Plan[String] =
    planned(Map("spec/a.md" -> text) ++ more).map(written(_, "spec/a.md"))

  /** The body of a design note after the same. */
  private def body(text: String, more: (String, String)*): Plan[String] =
    after(note()(text), more*).map(_.stripPrefix(note()("").stripSuffix("\n")).stripSuffix("\n"))

  private def fields(plan: NewIdPlan, path: String, key: String): List[String] =
    written(plan, path).linesIterator.filter(_.startsWith(s"$key:")).toList

  "a plan" - {
    "has the new file with its heading and the former id, and deletes the old one" in
      planned().map { plan =>
        assert(plan.newId.show == "UI-0001")
        assert(plan.newFile.value == "kb/bundles/work/UI-0001-local-host.md")
        assert(plan.edits.deletes == Set(store("kb/bundles/work/0036-local-host.md")))
        assert(
          written(plan, "work/UI-0001-local-host.md") ==
            intent("former_ids: [\"0036\"]")("# UI-0001: Local host\n\nText of 0036.")
        )
        assert(written(plan, "work/index.md") == workIndex.replace("0036-local-host", "UI-0001-local-host"))
        assert(plan.edits.writes.size == 2)
      }
    "shows each line that changes, by its number afterwards" in
      planned(Map("work/0036-local-host.md" -> intent()("# 0036: Local host\n\nSee [it](0036-local-host.md)."))).map(
        plan =>
          assert(plan.changes.map(change =>
            (change.file.value.stripPrefix("kb/bundles/work/"), change.line, change.before.toList, change.after.toList)
          ).toList == List(
            ("UI-0001-local-host.md", 7, Nil, List("former_ids: [\"0036\"]")),
            ("UI-0001-local-host.md", 10, List("# 0036: Local host"), List("# UI-0001: Local host")),
            (
              "UI-0001-local-host.md",
              12,
              List("See [it](0036-local-host.md)."),
              List("See [it](UI-0001-local-host.md).")
            ),
            (
              "index.md",
              11,
              List("* [Host](0036-local-host.md) - Text."),
              List("* [Host](UI-0001-local-host.md) - Text.")
            )
          ))
      )
    "keeps every other character, with CRLF and without a last line ending" in {
      val text = intent("tags: [ a,b ]   ")("# 0036: Local host\n\n\n  *odd*  text\\\nlast").stripSuffix("\n").replace(
        "\n",
        "\r\n"
      )
      planned(Map("work/0036-local-host.md" -> text)).map(plan =>
        assert(
          written(plan, "work/UI-0001-local-host.md") ==
            text.replace("# 0036", "# UI-0001").replaceFirst("\r\n---\r\n", "\r\nformer_ids: [\"0036\"]\r\n---\r\n")
        )
      )
    }
    "adds to the former ids that are there" in
      (for
        flow  <- planned(Map("work/0036-local-host.md" -> intent("former_ids: ['0007']")("x")))
        block <-
          planned(Map("work/0036-local-host.md" -> intent("former_ids:", "  - 0007", "", "# Why", "tags: [x]")("x")))
      yield
        assert(fields(flow, "work/UI-0001-local-host.md", "former_ids") == List("former_ids: [\"0007\", \"0036\"]"))
        assert(
          written(block, "work/UI-0001-local-host.md") ==
            intent("former_ids: [\"0007\", \"0036\"]", "", "# Why", "tags: [x]")("x")
        ))
    "can give an exact id, also without a prefix" in
      (for
        prefixed <- planned(id = exactly("ui-7"))
        plain    <- planned(id = exactly("40"))
      yield
        assert(prefixed.newFile.value.endsWith("/UI-0007-local-host.md"))
        assert(plain.newFile.value.endsWith("/0040-local-host.md")))
    "does not change a heading without the id" in
      planned(Map("work/0036-local-host.md" -> intent()("# 00361 hosts\n\n## 0036"))).map(plan =>
        assert(written(plan, "work/UI-0001-local-host.md").endsWith("# 00361 hosts\n\n## 0036\n"))
      )
    "gives the same knowledge base after the commit" in
      (for
        root <- directory(files(Map("spec/a.md" -> note()("[0036](../work/0036-local-host.md)"))))
        disk    = KnowledgeStore.disk(root, bundles)
        request = NewIdRequest(key("work:/0036-local-host.md"), next("UI"), mirrors, checks)
        editor  <- Env.run(disk: KnowledgeReader)(RecordEditor.live)
        plan    <- editor.planNewId(request)
        before  <- disk.snapshot
        _       <- disk.commit(plan.edits)
        after   <- disk.snapshot
        _       <- editor.verify(plan)
        _       <- Path.run(at(root, "kb/bundles/spec/a.md").write(note()("gone")))
        changed <- Abort.run[RecordEditException](editor.verify(plan))
      yield
        assert(before.texts == plan.edits.base.texts)
        assert(after.texts == plan.edits.applied.texts)
        assert(changed.isFailure))
  }

  "a reference to the record" - {
    "changes in a link, with the old id in its text and not in its fragment" in
      body("[intent 0036](../work/0036-local-host.md#approach)").map(text =>
        assert(text == "[intent UI-0001](../work/UI-0001-local-host.md#approach)")
      )
    "changes in every form of an inline link" in {
      val links =
        "x [`0036-local-host.md`](../work/0036-local-host.md) and [**0036**: a]( <../work/0036-local-host.md> \"0036-local-host.md\"),\n" +
          "> * [a\n>   b](../work/0036-local-host.md?x#y)\n\n| a |\n| --- |\n| [c](../work/0036-local-host.md) |"
      body(links).map(text =>
        assert(text ==
          "x [`UI-0001-local-host.md`](../work/UI-0001-local-host.md) and [**UI-0001**: a]( <../work/UI-0001-local-host.md> \"0036-local-host.md\"),\n" +
          "> * [a\n>   b](../work/UI-0001-local-host.md?x#y)\n\n| a |\n| --- |\n| [c](../work/UI-0001-local-host.md) |")
      )
    }
    "changes from the bundle root" in
      planned(Map("work/note.md" -> note()("[a](/0036-local-host.md)"))).map(plan =>
        assert(written(plan, "work/note.md").endsWith("[a](/UI-0001-local-host.md)\n"))
      )
    "is not a link to another record with the number, or another place of the line" in {
      val line = "[0036](/0036-other.md), [x](/archive/x0036-local-host.md), `0036-local-host.md` and " +
        "<https://example.com/blob/0123456/0036-local-host.md>"
      planned(Map(
        "work/0036-other.md"               -> intent()(),
        "work/archive/x0036-local-host.md" -> note()("x"),
        "work/note.md"                     -> note()(s"[a](/0036-local-host.md), $line")
      )).map(plan => assert(written(plan, "work/note.md").endsWith(s"[a](/UI-0001-local-host.md), $line\n")))
    }
    "changes in a path field, and keeps its quotes" in
      (for
        resource <- after(note("resource: \"../work/0036-local-host.md#x\" # 0036")("x"))
        sources  <- after(note(
          "sources:",
          "- resource: ../work/0036-local-host.md",
          "  title: Host",
          "- resource: https://x.org"
        )("x"))
      yield
        assert(resource == note("resource: \"../work/UI-0001-local-host.md#x\" # 0036")("x"))
        assert(sources == note(
          "sources:",
          "- resource: ../work/UI-0001-local-host.md",
          "  title: Host",
          "- resource: https://x.org"
        )("x")))
    "changes in a successor, which becomes a path" in
      planned(Map(
        "work/0001-a.md" -> intent("superseded_by: 0036")(),
        "work/0002-b.md" -> intent("superseded_by: 0036-local-host.md")(),
        "work/0003-c.md" -> intent("superseded_by: '/0036-local-host.md'")()
      )).map { plan =>
        assert(fields(plan, "work/0001-a.md", "superseded_by") == List("superseded_by: /UI-0001-local-host.md"))
        assert(fields(plan, "work/0002-b.md", "superseded_by") == List("superseded_by: UI-0001-local-host.md"))
        assert(fields(plan, "work/0003-c.md", "superseded_by") == List("superseded_by: '/UI-0001-local-host.md'"))
      }
    "changes in a capability" in
      planned(Map("work/0001-a.md" -> intent("capability: work:/0036-local-host.md")())).map(plan =>
        assert(fields(plan, "work/0001-a.md", "capability") == List("capability: work:/UI-0001-local-host.md"))
      )
    "changes in a list of predecessors" in {
      val old                                     = decision("state: Superseded", "superseded_by: /0009-new.md")()
      def supersedes(keys: String*): Plan[String] =
        planned(
          Map(
            "spec/0002-a.md"   -> old,
            "spec/0004-b.md"   -> old,
            "spec/0009-new.md" -> decision(("state: Accepted" +: keys)*)()
          ),
          "spec:/0004-b.md",
          next("KB")
        ).map(written(_, "spec/0009-new.md").linesIterator.slice(5, 8).mkString("|"))
      for
        flow  <- supersedes("supersedes: [\"0002\", \"0004\"]", "tags: [\"0004\"]")
        block <- supersedes("supersedes:", "- 0002-a", "- 0004-b")
      yield
        assert(flow == "supersedes: [\"0002\", \"KB-0001\"]|tags: [\"0004\"]|---")
        assert(block == "supersedes:|- 0002-a|- KB-0001-b")
    }
  }

  "a new id is refused" - {
    "when the prefix is not registered" in
      refused(Map("spec/0001-a.md" -> decision()()), "spec:/0001-a.md").map { error =>
        assert(error.getMessage.contains("`UI` is not registered"))
        assert(error.getMessage.contains("spec:/index.md"))
        assert(error.getMessage.contains("`KB` (The tool)"))
      }
    "when a record has or had it" in
      (for
        has <- refused(id = exactly("1"))
        had <- refused(Map("work/0001-a.md" -> intent("former_ids: [\"KB-0001\"]")()), id = exactly("KB-1"))
      yield
        val by = Chunk(store("kb/bundles/work/0001-a.md"))
        assert(List(has, had).collect { case RecordEditException.IdTaken(id, `by`) => id.show } ==
          List("0001", "KB-0001")))
    "when the record is mirrored, has no id, or is none" in {
      val more = Map(
        "spec/upstream/0001-a.md" -> decision()(),
        "spec/use-yaml.md"        -> decision()(),
        "spec/0001-note.md"       -> note()("x")
      )
      for
        mirrored <- refused(more, "spec:/upstream/0001-a.md", next("KB"))
        noId     <- refused(more, "spec:/use-yaml.md", next("KB"))
        other    <- refused(more, "spec:/0001-note.md", next("KB"))
        gone     <- refused(more, "spec:/gone.md", next("KB"))
      yield assert(List(mirrored, noId, other, gone) == List(
        RecordEditException.MirroredRecord(store("kb/bundles/spec/upstream/0001-a.md")),
        RecordEditException.NoId(store("kb/bundles/spec/use-yaml.md")),
        RecordEditException.NotARecord(key("spec:/0001-note.md")),
        RecordEditException.NotARecord(key("spec:/gone.md"))
      ))
    }
    "when a reference can name two records" in
      (for
        id   <- refused(Map("work/0001-a.md" -> intent("superseded_by: 0036")(), "work/0036-other.md" -> intent()()))
        name <- refused(
          Map(
            "spec/x/0004-b.md" -> decision()(),
            "spec/y/0004-b.md" -> decision()(),
            "spec/0009-c.md"   -> decision("supersedes: [0004-b]")()
          ),
          "spec:/x/0004-b.md",
          next("KB")
        )
      yield
        assert(id.getMessage.contains("kb/bundles/work/0001-a.md:7: `superseded_by: 0036`"))
        assert(id.getMessage.contains("Write the path"))
        assert(name.getMessage.contains("kb/bundles/spec/0009-c.md:5: `supersedes: 0004-b`")))
    "when a link goes to the heading with the id" in
      (for
        other   <- refused(Map("work/note.md" -> note()("[a](/0036-local-host.md#0036-local-host)")))
        own     <- refused(Map("work/0036-local-host.md" -> intent()("# 0036: Local host\n\n[a](#0036-local-host)")))
        escaped <- refused(Map("work/note.md" -> note()("[a](/0036-local-host.md#%30036%2dlocal-host)")))
      yield
        assert(escaped.getMessage.startsWith("kb/bundles/work/note.md:7: the link to"), escaped.getMessage)
        assert(
          other.getMessage.startsWith("kb/bundles/work/note.md:7: the link to `/0036-local-host.md#0036-local-host`")
        )
        assert(own.getMessage.startsWith("kb/bundles/work/0036-local-host.md:")))
    "when a file has the name in another letter case" in
      refused(Map("work/ui-0001-local-host.md" -> note()("x"))).map(error =>
        assert(error == RecordEditException.FileExists(
          store("kb/bundles/work/UI-0001-local-host.md"),
          store("kb/bundles/work/ui-0001-local-host.md")
        ))
      )
    "when a reference has a form that the plan does not change" in {
      def place(path: String, text: String): String < (Abort[HostingException] & Async) =
        refused(Map(path -> text)).map {
          case RecordEditException.ReferencesChanged(Chunk(change)) =>
            s"${change.document.value.stripPrefix("kb/bundles/")}:${change.line.getOrElse(0)}"
          case other => other.toString
        }
      for
        mirrored   <- place("spec/upstream/a.md", note()("[a](../../work/0036-local-host.md)"))
        definition <- place("spec/a.md", note()("[a]\n\n[a]: ../work/0036-local-host.md"))
        escaped    <- place("spec/a.md", note()("[a](../work/0036%2Dlocal-host.md)"))
        field      <- place("spec/a.md", note("resource: ../work/0036%2Dlocal-host.md")("x"))
        twice      <- place(
          "spec/a.md",
          note("sources: [{resource: ../work/0036-local-host.md, title: ../work/0036-local-host.md}]")("x")
        )
      yield assert(
        List(mirrored, definition, escaped, field, twice) ==
          List("spec/upstream/a.md:7", "spec/a.md:7", "spec/a.md:7", "spec/a.md:5", "spec/a.md:5")
      )
    }
    "when the new file takes over a reference" in
      refused(
        Map(
          "v2/index.md"           -> "---\nokf_version: \"0.2\"\nrecord_prefixes: {UI: Screens}\n---\n\n# X\n",
          "v2/UI-0001-host.md"    -> note()("x"),
          "v2/notes/0036-host.md" -> decision()(),
          "v2/notes/a.md"         -> note("resource: UI-0001-host.md")("x")
        ),
        "v2:/notes/0036-host.md"
      ).map { error =>
        assert(error.getMessage.contains("kb/bundles/v2/notes/a.md:5: `resource: UI-0001-host.md`"))
        assert(error.getMessage.contains(
          "names kb/bundles/v2/UI-0001-host.md, and would name kb/bundles/v2/notes/UI-0001-host.md"
        ))
      }
    "when the frontmatter has no place for the former id" in
      refused(Map("work/0036-local-host.md" -> "---\n{type: Intent, title: X}\n---\n\nx\n")).map(error =>
        assert(error == RecordEditException.FormerIdsNotPlaced(store("kb/bundles/work/0036-local-host.md")))
      )
  }

  "the checks of the host" - {

    /** Gives one finding for each title that has the text, about the index of the bundle `work`. */
    def counting(text: String, message: Concept => String = _.path): CheckPlan =
      val found = Rule(
        rule("custom-count"),
        Severity.Warning,
        context =>
          for
            (placed, document) <- context.knowledge.concepts
            if document.path.contains(text)
          yield Issue.at(DocKey(placed.label, "index.md"), message(document))
      )
      CheckPlan(RulePlan.merge(Chunk(RuleSet("custom", Chunk(found))), PolicyLayer()), mirrors)

    "refuse a plan with one more finding of the same kind" in
      refused(Map("work/UI-0009-x.md" -> intent()()), checks = Chunk(counting("UI-"))).map {
        case RecordEditException.FindingsAdded(findings) =>
          assert(findings.map((path, finding) => (path.map(_.value), finding.message)) == Chunk(
            (Present("kb/bundles/work/index.md"), "UI-0009-x.md"),
            (Present("kb/bundles/work/index.md"), "UI-0010-local-host.md")
          ))
        case other => throw IllegalStateException(s"got $other")
      }
    "accept a message with the new file name" in
      planned(checks = Chunk(counting("local-host"))).map(plan => assert(plan.newId.show == "UI-0001"))
    "accept a finding about the record that was there before" in
      planned(Map("work/0036-local-host.md" -> intent("my_key: 1")("[a](/gone.md)"))).map(plan =>
        assert(plan.newId.show == "UI-0001")
      )
  }

  "the mentions of a plan" - {
    "are the lines that a person should read" in {
      val text = "See intent 0036 for the host.\n\n`0036-local-host.md` and [a](/0036-local-host.md).\n\n" +
        "Not KB-0036, 00361, /0036-other.md or x0036-local-host.md."
      planned(Map(
        "work/note.md"       -> note()(text),
        "README.md"          -> "[host](work/0036-local-host.md)\n",
        "spec/upstream/a.md" -> note()("0036")
      )).map(plan =>
        assert(plan.mentions.map(mention =>
          (mention.file.value.stripPrefix("kb/bundles/"), mention.line, mention.kind)
        ).toList == List(
          ("README.md", 1, MentionKind.FileName),
          ("work/UI-0001-local-host.md", 12, MentionKind.Id),
          ("work/note.md", 7, MentionKind.Id),
          ("work/note.md", 9, MentionKind.FileName)
        ))
      )
    }
  }
