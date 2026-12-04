/** Tests for the ids of decision records and intents in the commands, and for `kb record rekey`. */

import kyo.*
import kyo.test.*
import KbFixtures.*

/** A repository with the running example of the specification `knowledge-base-records`. */
object KbRecordFixtures:

  def intent(title: String, extra: String = "", body: String = "Body."): String =
    s"""---
       |type: Intent
       |title: $title
       |description: "$title."
       |state: Backlog
       |kind: feature
       |created: 2026-07-28
       |state_since: 2026-07-28
       |$extra---
       |
       |# $title
       |
       |$body
       |""".stripMargin

  def decision(title: String, body: String = "Body."): String =
    s"""---
       |type: Decision Record
       |title: $title
       |description: "$title."
       |state: Accepted
       |decided: 2026-07-28
       |---
       |
       |# $title
       |
       |$body
       |""".stripMargin

  val intentIndex: String =
    """---
      |okf_version: "0.3"
      |title: Intent
      |description: "The work."
      |intent: true
      |system: pkg:pypi/demo
      |capability_bundle: demo
      |record_prefixes:
      |  KB: The knowledge base
      |  UI: Screens
      |---
      |
      |# Intent
      |
      |* [0001 A](/0001-a.md) - A.
      |* [0036 Host](/0036-local-host.md) - Host.
      |* [0036 Other](/0036-other.md) - Other.
      |""".stripMargin

  val host: String = intent("Host").replace("# Host", "# 0036 — Host")

  /** Two intents share `0036`, and a design note links to one of them. */
  val example: Chunk[(String, String)] = Chunk(
    "kb/bundles/intent/index.md"           -> intentIndex,
    "kb/bundles/intent/0001-a.md"          -> intent("A"),
    "kb/bundles/intent/0036-local-host.md" -> host,
    "kb/bundles/intent/0036-other.md"      -> intent("Other"),
    "kb/bundles/demo/design/note.md"       ->
      """---
        |type: Design Note
        |title: Note
        |description: "Note."
        |---
        |
        |# Note
        |
        |See [intent 0036](../../intent/0036-local-host.md).
        |""".stripMargin
  )

  /** One intent that had the id `0036`, and which no record has now. */
  val renamed: Chunk[(String, String)] = Chunk(
    "kb/bundles/intent/index.md"              -> intentIndex,
    "kb/bundles/intent/0001-a.md"             -> intent("A"),
    "kb/bundles/intent/UI-0001-local-host.md" -> intent("Host", extra = "former_ids: [\"0036\"]\n")
  )

  /** The root of the knowledge base. A later file replaces an earlier one with the same path. */
  def store(files: Seq[(String, String)]): Path < (Sync & Abort[Throwable]) =
    withStore(files*)(_.root)

  def read(kbRoot: Path, file: String): String < (Sync & Abort[Throwable]) =
    Path.run(directory(repository(kbRoot), file).read)

  def exists(kbRoot: Path, file: String): Boolean < (Sync & Abort[Throwable]) =
    Path.run(directory(repository(kbRoot), file).exists)

  /**
   * Every file of the store with its text. It does not go into `.git`, where git can delete files in the background.
   */
  def texts(kbRoot: Path): Map[String, String] < Sync =
    Sync.defer {
      val root                                                 = KbPath.toNio(repository(kbRoot))
      def in(directory: java.nio.file.Path): Seq[java.io.File] =
        directory.toFile.listFiles.toSeq.filter(_.getName != ".git").flatMap(file =>
          if file.isDirectory then in(file.toPath) else Seq(file)
        )
      in(root).map(file => root.relativize(file.toPath).toString -> java.nio.file.Files.readString(file.toPath)).toMap
    }

  def repository(kbRoot: Path): Path = Path(kbRoot.parts.dropRight(1)*)

  def git(kbRoot: Path, arguments: String*): String < (Sync & Abort[Throwable]) =
    val settings =
      Seq("user.name=Test", "user.email=test@example.com", "commit.gpgsign=false", "core.hooksPath=/dev/null")
    start(Seq("git", "-C", repository(kbRoot).toString) ++ settings.flatMap(Seq("-c", _)) ++ arguments).map(ended =>
      if ended.exit == 0 then ended.out
      else Abort.fail(RuntimeException(s"git ${arguments.mkString(" ")}: ${ended.err}"))
    )

  /** The same as [[store]], as a git repository in which everything is in a commit. */
  def committed(files: Seq[(String, String)]): Path < (Sync & Abort[Throwable]) =
    for
      kbRoot <- store(files)
      _      <- git(kbRoot, "init", "--quiet")
      _      <- git(kbRoot, "add", "--all")
      _      <- git(kbRoot, "commit", "--quiet", "--message", "Start")
    yield kbRoot

import KbRecordFixtures.*

class KbRecordIdTests extends Test[Any]:

  // One test at a time, because each starts processes, and the time limit counts while they wait for a processor.
  override def config: RunConfig = super.config.globallySequential(true)

  "every form of an id" - {
    "has a prefix, in any letter case and without the zeros" in {
      for
        kbRoot  <- store(renamed)
        shown   <- process(kbRoot, "intent", "show", "ui-1")
        byName  <- process(kbRoot, "intent", "show", "UI-0001-local-host", "--json")
        listed  <- process(kbRoot, "intent", "list")
        started <- process(kbRoot, "intent", "start", "ui-0001")
      yield
        assert(shown.exit == 0 && shown.out.startsWith("intent UI-0001 — Host"), shown.toString)
        assert(ujson.read(byName.out)("id").str == "UI-0001")
        assert(listed.out.contains("  0001    A") && listed.out.contains("  UI-0001 Host"), listed.out)
        assert(started.exit == 0 && started.out.contains("intent UI-0001"), started.toString)
    }
    "fails when two intents share it, in the commands that show and in those that change" in {
      for
        kbRoot     <- store(example)
        before     <- texts(kbRoot)
        shown      <- process(kbRoot, "intent", "show", "0036")
        started    <- process(kbRoot, "intent", "start", "36")
        superseded <- process(kbRoot, "intent", "supersede", "0001", "--by", "0036")
        after      <- texts(kbRoot)
      yield
        Seq(shown, started, superseded).foreach(ended =>
          assert(ended.exit != 0 && ended.out.isEmpty, ended.toString)
          assert(ended.err.contains("0036-local-host") && ended.err.contains("0036-other"), ended.err)
        )
        assert(before == after)
    }
    "is for a decision too, also when two bundles share it" in {
      val files = Seq(
        "kb/bundles/demo/decisions/KB-0002-use-yaml.md" -> decision("Use YAML"),
        "kb/bundles/demo/decisions/0001-here.md"        -> decision("Here"),
        "kb/bundles/intent/index.md"                    -> intentIndex,
        "kb/bundles/intent/decisions/0001-there.md"     -> decision("There")
      )
      for
        kbRoot <- store(files)
        shown  <- process(kbRoot, "decision", "show", "kb-2")
        listed <- process(kbRoot, "decision", "list")
        shared <- process(kbRoot, "decision", "show", "0001")
        chosen <- process(kbRoot, "decision", "show", "0001", "--bundle", "intent")
      yield
        assert(shown.exit == 0 && shown.out.startsWith("KB-0002 — Use YAML"), shown.toString)
        assert(listed.out.indexOf("0001") < listed.out.indexOf("KB-0002"), listed.out)
        assert(
          shared.exit != 0 && shared.err.contains("0001-here") && shared.err.contains("0001-there"),
          shared.toString
        )
        assert(chosen.out.startsWith("0001 — There"), chosen.toString)
    }
  }

  "a former id" - {
    "is followed by a command that shows, which says so apart from its output" in {
      for
        kbRoot <- store(renamed)
        shown  <- process(kbRoot, "intent", "show", "0036", "--json")
      yield
        assert(shown.exit == 0, shown.toString)
        assert(ujson.read(shown.out)("id").str == "UI-0001")
        assert(shown.err.contains("`0036` is now `UI-0001`"), shown.err)
    }
    "is refused by a command that changes a record" in {
      for
        kbRoot     <- store(renamed)
        before     <- texts(kbRoot)
        started    <- process(kbRoot, "intent", "start", "0036")
        superseded <- process(kbRoot, "intent", "supersede", "0001", "--by", "0036")
        rekeyed    <- process(kbRoot, "record", "rekey", "0036", "--prefix", "KB")
        after      <- texts(kbRoot)
      yield
        Seq(started, superseded, rekeyed).foreach(ended =>
          assert(ended.exit != 0 && ended.err.contains("UI-0001"), ended.toString)
        )
        assert(before == after)
    }
    "is not used while a record of another bundle has the id" in {
      val files = Seq(
        "kb/bundles/demo/decisions/KB-0001-old.md" ->
          decision("Old").replace("state: Accepted", "state: Accepted\nformer_ids: [\"0007\"]"),
        "kb/bundles/intent/index.md"                -> intentIndex,
        "kb/bundles/intent/decisions/0007-there.md" -> decision("There")
      )
      for
        kbRoot <- store(files)
        shown  <- process(kbRoot, "decision", "show", "0007")
      yield assert(
        shown.exit == 0 && !shown.err.contains("note:") && shown.out.startsWith("0007 — There"),
        shown.toString
      )
    }
  }

  "a new intent" - {
    def create(kbRoot: Path, options: String*): Ended < Sync =
      process(kbRoot, Seq("intent", "new", "--title", "New", "--description", "New.", "--kind", "feature") ++ options*)

    "gets the next id of a prefix" in {
      for
        kbRoot    <- store(example)
        first     <- create(kbRoot, "--prefix", "UI")
        second    <- create(kbRoot, "--prefix", "ui")
        refreshed <- process(kbRoot, "refresh", "markdown")
        text      <- read(kbRoot, "kb/bundles/intent/UI-0001-new.md")
        index     <- read(kbRoot, "kb/bundles/intent/index.md")
      yield
        assert(first.exit == 0 && first.out.contains("UI-0001-new.md"), first.toString)
        assert(second.exit == 0 && second.out.contains("UI-0002-new.md"), second.toString)
        assert(text.contains("\n# UI-0001 — New\n"), text)
        assert(refreshed.exit == 0, refreshed.toString)
        // The generated part of the index has the records without a prefix first.
        val places = Seq("[0001 A", "[0036 Other", "[UI-0001 New", "[UI-0002 New").map(index.lastIndexOf(_))
        assert(!places.contains(-1) && places == places.sorted, index)
    }
    "gets the next id without a prefix when none is asked for" in {
      for
        kbRoot <- store(example)
        ended  <- create(kbRoot)
      yield assert(ended.exit == 0 && ended.out.contains("0037-new.md"), ended.toString)
    }
    "does not get a prefix that the bundle does not register" in {
      for
        kbRoot  <- store(example)
        before  <- texts(kbRoot)
        unknown <- create(kbRoot, "--prefix", "EXT")
        invalid <- create(kbRoot, "--prefix", "U-I")
        after   <- texts(kbRoot)
      yield
        assert(unknown.exit != 0 && unknown.err.contains("`KB`") && unknown.err.contains("`UI`"), unknown.toString)
        assert(invalid.exit != 0 && invalid.err.contains("not a prefix"), invalid.toString)
        assert(before == after)
    }
  }

class KbRekeyTests extends Test[Any]:

  // One test at a time, because each starts processes, and the time limit counts while they wait for a processor.
  override def config: RunConfig = super.config.globallySequential(true)

  private val newFile = "kb/bundles/intent/UI-0001-local-host.md"
  private val oldFile = "kb/bundles/intent/0036-local-host.md"
  private val note    = "kb/bundles/demo/design/note.md"

  "the preview" - {
    "shows the change and writes nothing" in {
      for
        kbRoot <- committed(example)
        before <- texts(kbRoot)
        ended  <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI")
        after  <- texts(kbRoot)
      yield
        assert(ended.exit == 0, ended.toString)
        assert(ended.out.startsWith(s"intent 0036 -> UI-0001\n  $oldFile -> UI-0001-local-host.md\n"), ended.out)
        assert(ended.out.contains(s"$note:9"), ended.out)
        assert(ended.out.contains("+ See [intent UI-0001](../../intent/UI-0001-local-host.md)."), ended.out)
        assert(ended.out.contains("nothing written"), ended.out)
        assert(before == after)
    }
    "is also JSON, and needs no git repository" in {
      for
        kbRoot <- store(example)
        ended  <- process(kbRoot, "record", "rekey", "intent:/0036-local-host.md", "--id", "ui-7", "--json")
      yield
        assert(ended.exit == 0, ended.toString)
        val json = ujson.read(ended.out)
        assert(json("newId").str == "UI-0007" && json("newFile").str == "kb/bundles/intent/UI-0007-local-host.md")
        assert(!json("written").bool && !json("repositorySearched").bool)
        assert(json("changes").arr.exists(change => change("file").str == note && change("line").num == 9))
    }
    "needs exactly one of --prefix and --id" in {
      for
        kbRoot <- store(example)
        both   <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--id", "UI-0007")
        none   <- process(kbRoot, "record", "rekey", "0036-local-host")
      yield
        assert(both.exit != 0 && both.err.contains("Only one of the two"), both.toString)
        assert(none.exit != 0 && none.err.contains("--prefix") && none.err.contains("--id"), none.toString)
    }
    "fails for a name that records of two bundles share, and takes the address that it lists" in {
      val index = intentIndex.replace("* [0036 Host](/0036-local-host.md) - Host.\n", "")
      val files = Seq(
        "kb/bundles/demo/decisions/0001-use-yaml.md"   -> decision("Use YAML"),
        "kb/bundles/intent/index.md"                   -> index,
        "kb/bundles/intent/decisions/0001-use-yaml.md" -> decision("Use YAML")
      )
      for
        kbRoot <- store(files)
        shared <- process(kbRoot, "record", "rekey", "0001-use-yaml", "--prefix", "KB")
        chosen <- process(kbRoot, "record", "rekey", "intent:/decisions/0001-use-yaml.md", "--prefix", "KB")
      yield
        assert(shared.exit != 0 && shared.err.contains("demo:/decisions/0001-use-yaml.md"), shared.toString)
        assert(shared.err.contains("intent:/decisions/0001-use-yaml.md"), shared.err)
        assert(chosen.exit == 0 && chosen.out.startsWith("decision 0001 -> KB-0001"), chosen.toString)
    }
  }

  "finds the intents of every bundle that has them" in {
    val files = Seq("kb/bundles/work/index.md" -> intentIndex, "kb/bundles/work/0009-more.md" -> intent("More"))
    for
      kbRoot <- store(renamed ++ files.map((path, text) => (path, text.replaceAll("(?m)^\\* .*\\R", ""))))
      ended  <- process(kbRoot, "record", "rekey", "0009", "--prefix", "KB")
    yield assert(ended.exit == 0 && ended.out.contains("kb/bundles/work/0009-more.md"), ended.toString)
  }

  "with --write" - {
    "the files are as in the preview, and the checks report nothing more" in {
      for
        kbRoot  <- committed(example)
        checked <- process(kbRoot, "check")
        about   <- process(kbRoot, "intent", "check")
        ended   <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
        record  <- read(kbRoot, newFile)
        linked  <- read(kbRoot, note)
        index   <- read(kbRoot, "kb/bundles/intent/index.md")
        old     <- exists(kbRoot, oldFile)
        again   <- process(kbRoot, "check")
        intents <- process(kbRoot, "intent", "check")
      yield
        assert(ended.exit == 0 && ended.out.contains("written."), ended.toString)
        assert(!old)
        assert(record.contains("former_ids: [\"0036\"]") && record.contains("\n# UI-0001 — Host\n"), record)
        assert(linked.contains("See [intent UI-0001](../../intent/UI-0001-local-host.md)."), linked)
        assert(index.contains("* [UI-0001 Host](/UI-0001-local-host.md) - Host."), index)
        assert(again.out.linesIterator.length <= checked.out.linesIterator.length, again.out)
        assert(!again.out.contains("link-broken"), again.out)
        assert(about.out.contains("intent-duplicate-id") && !intents.out.contains("intent-duplicate-id"), intents.out)
    }
    "nothing is written when a mirrored document links to the record" in {
      val mirrored = Seq(
        "kb/bundles/intent/sync.yaml"             -> "repo: finos/morphir\nroot: sources\n",
        "kb/bundles/intent/sources/docs/guide.md" ->
          "---\ntype: Reference\ntitle: Guide\n---\n\nSee [it](../../0036-local-host.md).\n"
      )
      for
        kbRoot <- committed(example ++ mirrored)
        before <- texts(kbRoot)
        ended  <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
        after  <- texts(kbRoot)
      yield
        assert(ended.exit != 0 && ended.err.contains("kb/bundles/intent/sources/docs/guide.md:6"), ended.toString)
        assert(before == after)
    }
    "nothing is written when a document has a text that is not in a commit" in
      Path.run {
        for
          kbRoot <- committed(example)
          _      <- directory(repository(kbRoot), note).append("\nOne more paragraph.\n")
          before <- texts(kbRoot)
          ended  <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
          after  <- texts(kbRoot)
        yield
          assert(ended.exit != 0 && ended.err.contains(note), ended.toString)
          assert(before == after)
      }
    "nothing is written when git does not know a file that would change" in {
      for
        kbRoot <- committed(example :+ (".gitignore" -> "note.md\n"))
        ended  <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
        old    <- exists(kbRoot, oldFile)
      yield assert(ended.exit != 0 && ended.err.contains(note) && old, ended.toString)
    }
    "nothing is written without a git repository" in {
      for
        kbRoot <- store(example)
        ended  <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
        old    <- exists(kbRoot, oldFile)
      yield assert(ended.exit != 0 && ended.err.contains("not in a git repository") && old, ended.toString)
    }
    "the error after a part of the files gives the command that restores them" in {
      // The new file can be written, and the changed design note cannot.
      def writable(kbRoot: Path, yes: Boolean): Boolean < Sync =
        Sync.defer(KbPath.toNio(directory(repository(kbRoot), "kb/bundles/demo/design")).toFile.setWritable(yes))
      for
        kbRoot  <- committed(example)
        before  <- texts(kbRoot)
        _       <- writable(kbRoot, false)
        ended   <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
        _       <- writable(kbRoot, true)
        created <- exists(kbRoot, newFile)
        restore = ended.err.linesIterator.map(_.trim).find(_.startsWith("git -C")).getOrElse("")
        restored <- start(Seq("sh", "-c", restore))
        after    <- texts(kbRoot)
      yield
        assert(ended.exit != 0 && created && restore.nonEmpty, ended.toString)
        assert(restored.exit == 0 && before == after, restored.toString)
    }
    "a decision gets a new id in a knowledge base without intents" in {
      val index =
        "---\nokf_version: \"0.3\"\ntitle: Demo\ndescription: \"Demo.\"\nrecord_prefixes:\n  KB: The knowledge base\n" +
          "---\n\n# Demo\n\n* [0001 Use YAML](/decisions/0001-use-yaml.md) - Use YAML.\n"
      for
        kbRoot <- committed(Seq(
          "kb/bundles/demo/index.md"                   -> index,
          "kb/bundles/demo/decisions/0001-use-yaml.md" -> decision("Use YAML")
        ))
        ended <- process(kbRoot, "record", "rekey", "0001", "--prefix", "KB", "--write")
        moved <- exists(kbRoot, "kb/bundles/demo/decisions/KB-0001-use-yaml.md")
      yield assert(ended.exit == 0 && moved, ended.toString)
    }
  }

  "the other files of the repository" - {
    "are searched for the old file name and for the old id, and do not change" in {
      val readme  = "morphir/appkit/README.md"
      val source  = "src/Host.scala"
      val ignored = "out/log.txt"
      val files   = Seq(
        readme                     -> "Host\n\nSee [it](../../kb/bundles/intent/0036-local-host.md).\n",
        source                     -> "// See intent 0036.\n// Port 0036 is another thing.\nval intent = 10036\n",
        ignored                    -> "intent 0036\n",
        ".gitignore"               -> "out/\n",
        "docs/Überblick notes.txt" -> "The Decision 0036 and the intents 0001 and 0036\n"
      )
      for
        kbRoot  <- committed(example ++ files)
        before  <- texts(kbRoot)
        ended   <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--json")
        text    <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI")
        written <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
        after   <- texts(kbRoot)
      yield
        val json  = ujson.read(ended.out)
        val found =
          json("mentions").arr.map(mention => (mention("kind").str, mention("file").str, mention("line").num.toInt))
        assert(json("repositorySearched").bool)
        assert(
          found.toSeq == Seq(
            ("file-name", readme, 3),
            // The entry of the other intent with the number.
            ("id", "kb/bundles/intent/index.md", 17),
            ("id", "docs/Überblick notes.txt", 1),
            ("id", source, 1)
          ),
          found.toString
        )
        val names = text.out.indexOf("lines that have the old file name and do not change (1)")
        val ids   = text.out.indexOf("lines that mention the old id and do not change (3)")
        assert(names >= 0 && names < text.out.indexOf(readme) && text.out.indexOf(readme) < ids, text.out)
        assert(ids < text.out.indexOf(source), text.out)
        assert(written.exit == 0, written.toString)
        files.foreach((file, _) => assert(before.get(file) == after.get(file), file))
    }
    "are not searched without a git repository, and the command says so" in {
      for
        kbRoot <- store(example)
        ended  <- process(kbRoot, "record", "rekey", "0036-local-host", "--prefix", "UI")
      yield assert(ended.exit == 0 && ended.out.contains("were not searched"), ended.toString)
    }
    "are searched from the root of the repository when the knowledge base is in a directory of it" in
      Path.run {
        for
          kbRoot <- store(example)
          top    <- scratch("outer")
          _      <- Sync.defer(java.nio.file.Files.move(KbPath.toNio(repository(kbRoot)), KbPath.toNio(top / "inner")))
          _      <- (top / "README.md").write("intent 0036\n")
          inner = top / "inner" / "kb"
          _     <- git(top / "any", "init", "--quiet")
          _     <- git(top / "any", "add", "--all")
          _     <- git(top / "any", "commit", "--quiet", "--message", "Start")
          ended <- process(inner, "record", "rekey", "0036-local-host", "--prefix", "UI", "--write")
          moved <- exists(inner, newFile)
        yield assert(ended.exit == 0 && moved && ended.out.contains("  README.md:1\n"), ended.toString)
      }
  }
