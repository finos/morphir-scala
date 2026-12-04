package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.hosting.internal.References
import morphir.knowledge.okf.StorePath

/** The scenarios of "Keep what every reference names", where the test edits the texts itself. */
class ReferencesTests extends Test[Any]:

  private val old: String     = "kb/bundles/work/0036-host.md"
  private val changed: String = "kb/bundles/work/UI-0001-host.md"

  private val mirrors: MirrorPolicy = MirrorPolicy(Chunk(store("kb/bundles/spec/upstream")))

  private def intent(keys: String*): String = concept(("type: Intent" +: keys).mkString("\n"))

  private def decision(keys: String*): String = concept(("type: Decision Record" +: keys).mkString("\n"))

  private def index(keys: String*): String = s"---\n${keys.map(_ + "\n").mkString}---\n\n# X\n"

  private val base: Map[String, String] = Map(
    "kb/bundles/work/index.md" -> index("okf_version: \"0.3\"", "intent: true"),
    "kb/bundles/spec/index.md" -> index("okf_version: \"0.3\""),
    old                        -> intent()
  )

  /**
   * The changes when the file gets its new name, `edits` are made, and nothing else. Each is without the new target.
   */
  private def changes(
      files: Map[String, String],
      edits: Map[String, String] = Map.empty
  ): List[String] < (Abort[HostingException] & Async) =
    val before = base ++ files
    val after  = before - old + (changed -> before(old)) ++ edits
    for
      first  <- memory(before).snapshot.map(References.read(_, mirrors))
      second <- memory(after).snapshot.map(References.read(_, mirrors))
    yield References.changes(first, second)(path => if path == store(old) then store(changed) else path)
      .map(change =>
        s"${change.document.value.stripPrefix("kb/bundles/")}${change.line.fold("")(line => s":$line")} ${change.reference}"
      ).toList

  private def one(file: String, text: String): List[String] < (Abort[HostingException] & Async) =
    changes(Map(s"kb/bundles/$file" -> text))

  "a new file name" - {
    "changes nothing when nothing names the file" in
      changes(Map("kb/bundles/work/0036-other.md" -> intent("superseded_by: 0036-x.md"))).map(found =>
        assert(found.isEmpty)
      )
    "changes a link that stays" in
      one("spec/a.md", concept("type: Note", "x\n\n[a](/a.md) and [host](../work/0036-host.md#approach)")).map(found =>
        assert(found == List("spec/a.md:7 the link to `../work/0036-host.md#approach`"))
      )
    "changes a link of an index, of a log, and of a mirrored document" in
      changes(Map(
        "kb/bundles/work/index.md"          -> (base("kb/bundles/work/index.md") + "\n* [host](0036-host.md)\n"),
        "kb/bundles/work/log.md"            -> "# Log\n\n[host](0036-host.md)\n",
        "kb/bundles/spec/upstream/index.md" -> "# X\n\n[host](../../work/0036-host.md)\n"
      )).map(found =>
        assert(found.map(_.takeWhile(_ != ':')) == List("spec/upstream/index.md", "work/index.md", "work/log.md"))
      )
    "changes a link with a definition, or with escapes" in
      one("work/a.md", concept("type: Note", "[host][h] and [again](0036%2Dhost.md)\n\n[h]: 0036-host.md")).map(found =>
        assert(found == List("work/a.md:5 the link to `0036-host.md`", "work/a.md:5 the link to `0036%2Dhost.md`"))
      )
    "changes a path field that no rule reports" in
      changes(Map(
        "kb/bundles/work/a.md" -> concept("type: Note\nresource: 0036-host.md"),
        "kb/bundles/spec/b.md" -> concept("type: Note\nsources:\n- resource: ../work/0036-host.md"),
        "kb/bundles/work/c.md" -> concept("type: Note\nstatus: deprecated\nsuperseded_by: /0036-host.md")
      )).map(found =>
        assert(found == List(
          "spec/b.md:3 `sources: ../work/0036-host.md`",
          "work/a.md:3 `resource: 0036-host.md`",
          "work/c.md:4 `superseded_by: /0036-host.md`"
        ))
      )
    "changes a capability before the release of the intent" in
      one("work/0001-a.md", intent("state: Backlog", "capability: work:/0036-host.md")).map(found =>
        assert(found == List("work/0001-a.md:4 `capability: work:/0036-host.md`"))
      )
    "changes a record id that named one record" in
      one("work/0001-a.md", intent("superseded_by: 0036")).map(found =>
        assert(found == List("work/0001-a.md:3 `superseded_by: 0036`"))
      )
    "changes a record id that named two records" in
      changes(Map(
        "kb/bundles/work/0001-a.md"     -> intent("superseded_by: 0036"),
        "kb/bundles/work/0036-other.md" -> intent()
      )).map(found => assert(found == List("work/0001-a.md:3 `superseded_by: 0036`")))
    "changes a predecessor by id or by file name" in {
      val files = Map(
        old                         -> decision("state: Superseded"),
        "kb/bundles/work/0040-a.md" -> decision("supersedes: [\"0036\", 0036-host]")
      )
      changes(files).map(found =>
        assert(found == List("work/0040-a.md:3 `supersedes: 0036`", "work/0040-a.md:3 `supersedes: 0036-host`"))
      )
    }
    "changes nothing when every reference has the new name" in {
      def intents(name: String, successor: String) = Map(
        "kb/bundles/spec/a.md" -> concept(s"type: Note\nresource: ../work/$name.md", s"[x](../work/$name.md#approach)"),
        "kb/bundles/work/0001-a.md" -> intent(s"superseded_by: $successor", s"capability: work:/$name.md")
      )
      def decisions(name: String, id: String) =
        Map("kb/bundles/work/0040-a.md" -> decision(s"supersedes: [\"$id\", $name]"))

      for
        first  <- changes(intents("0036-host", "0036"), intents("UI-0001-host", "/UI-0001-host.md"))
        second <- changes(
          decisions("0036-host", "0036") + (old -> decision()),
          decisions("UI-0001-host", "UI-0001")
        )
      yield assert(first ++ second == Nil)
    }
    "changes a fragment that gets lost" in
      changes(
        Map("kb/bundles/work/a.md" -> concept("type: Note", "[host](0036-host.md#approach)")),
        Map("kb/bundles/work/a.md" -> concept("type: Note", "[host](UI-0001-host.md)"))
      ).map(found => assert(found.length == 1))
    "changes a reference that the new file takes over" in {
      val files = Map(
        "kb/bundles/v2/index.md"        -> index("okf_version: \"0.2\""),
        "kb/bundles/v2/UI-0001-host.md" -> concept("type: Note"),
        "kb/bundles/v2/notes/a.md"      -> concept("type: Note\nresource: UI-0001-host.md")
      )
      changes(files, Map("kb/bundles/v2/notes/UI-0001-host.md" -> concept("type: Note"))).map(found =>
        assert(found == List("v2/notes/a.md:3 `resource: UI-0001-host.md`"))
      )
    }
  }
