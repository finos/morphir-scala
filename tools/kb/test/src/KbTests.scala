/**
 * Tests for the kb and intent commands, using kyo-test — the same framework the library modules use.
 *
 * {{{
 * mise run kb:test
 * }}}
 *
 * Cases marked *regression* pin behaviour that was once wrong. Three came out of the Codex review on #936 and one out
 * of dogfooding; none would have been caught by the manual checking that preceded them.
 */

import kyo.*
import kyo.test.*
import java.time.LocalDate

/** Fixtures shared across the suites. Nothing here touches the real knowledge base. */
object KbFixtures:
  val today: LocalDate       = LocalDate.parse("2026-07-28")
  val now: java.time.Instant = today.atStartOfDay(java.time.ZoneOffset.UTC).toInstant

  def scratch(label: String): Path < (Sync & Abort[Throwable]) =
    Sync.defer(Path(java.nio.file.Files.createTempDirectory(s"kb-test-$label-").toAbsolutePath.toString))

  /** What `kb intent check` finds, in a knowledge base that has an intent bundle. */
  def intentFindings(kb: Kb): Seq[Finding] < (Async & Abort[Throwable]) =
    KbCheck.intents(kb, now).map(_.getOrElse(throw IllegalStateException("no intent bundle")))

  /** What `kb check` finds in the decision records. */
  def registerFindings(kb: Kb): Seq[Finding] < (Async & Abort[Throwable]) =
    KbCheck.run(kb, None, now).map(
      _.filter(f => f.check.startsWith("decision-") || f.check.startsWith("superseded-by-"))
    )

  /** What `kb check` finds in one bundle `demo` with these files, next to the files that the scaffolder writes. */
  def findingsFor(files: (String, String)*): Seq[Finding] < (Async & Abort[Throwable]) =
    withFiles(files*).map(KbCheck.run(_, None, now))

  def withFiles(files: (String, String)*): Kb < (Sync & Abort[Throwable]) =
    withStore(files.map((path, text) => (s"kb/bundles/demo/$path", text))*)(kb => kb)

  /** A repository with a bundle `demo` and these files, by their path from its root. */
  def withStore[A, S](files: (String, String)*)(use: Kb => A < S): A < (S & Sync & Abort[Throwable]) =
    val loaded = Path.run {
      for
        kbRoot <- fixture(withIntent = false)
        store = Path(kbRoot.parts.dropRight(1)*)
        _  <- Kyo.foreachDiscard(Chunk.from(files))((path, text) => directory(store, path).write(text))
        kb <- KbStore.load(kbRoot)
      yield kb
    }
    loaded.map(use)

  /** The file or the directory at a path with `/` between its segments. */
  def directory(root: Path, path: String): Path = path.split('/').foldLeft(root)(_ / _)

  /** Starts the real command in a subprocess on this classpath. It gives the exit code and the combined output. */
  def command(kbRoot: Path, args: String*): (Int, String) < Sync =
    process(kbRoot, args*).map(ended => (ended.exit, ended.out + ended.err))

  /** The end of a process, with the text of each of its streams. */
  final case class Ended(exit: Int, out: String, err: String)

  def process(kbRoot: Path, args: String*): Ended < Sync =
    val launcher = java.nio.file.Path.of(sys.props("java.home"), "bin", "java").toString
    // The process is short, so it needs less time with the fast compiler and the small collector only.
    val short = Seq("-XX:TieredStopAtLevel=1", "-XX:+UseSerialGC")
    start((launcher +: short) ++ Seq("-cp", sys.props("java.class.path"), "KbApp") ++ args ++ Seq(
      "--kb",
      kbRoot.toString
    ))

  def start(command: Seq[String]): Ended < Sync =
    Sync.defer {
      // A file takes the second stream, because a process can wait when nobody reads one of two pipes.
      val errors  = java.nio.file.Files.createTempFile("kb-test", ".err")
      val builder = ProcessBuilder(command*).redirectError(errors.toFile)
      // CI sets options that make a JVM print its flags before the output of the command.
      Seq("JDK_JAVA_OPTIONS", "JAVA_TOOL_OPTIONS").foreach(builder.environment.remove)
      val process = builder.start()
      val output  = String(process.getInputStream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
      val exit    = process.waitFor()
      val failure = java.nio.file.Files.readString(errors)
      java.nio.file.Files.delete(errors)
      Ended(exit, output, failure)
    }

  /** The only intent that a text names. */
  def intentNamed(b: Bundle, text: String): Intent =
    KbRecords.toChange(text, KbIntent.find(b, text), KbIntent.wording(b, text))
      .mapFailure(IllegalStateException(_)).getOrThrow

  /** A minimal knowledge base: one ordinary bundle, optionally an intent bundle alongside it. */
  def fixture(withIntent: Boolean): Path < (Sync & Abort[Throwable]) =
    for
      root <- scratch("kb")
      kbRoot = root / "kb"
      _ <- KbScaffold.newBundle(kbRoot, "demo", None, "Demo", "A scratch bundle.", KbScaffold.OkfVersion, today)
      _ <-
        if !withIntent then ((): Unit < (Sync & Abort[Throwable]))
        else KbIntentEdit.initBundle(kbRoot, "intent", Some("pkg:pypi/demo"), Some("demo"), 60, today).map(_ => ())
    yield kbRoot

  /** A knowledge base with one intent already created, returned loaded. */
  def withOneIntent(title: String, kind: IntentKind): (Path, Kb, Bundle, Intent) < (Sync & Abort[Throwable]) =
    for
      kbRoot <- fixture(withIntent = true)
      kb0    <- KbStore.load(kbRoot)
      b0 = KbIntent.findBundle(kb0).get
      _  <- KbIntentEdit.create(b0, title, "Something.", kind, false, None, Nil, today)
      kb <- KbStore.load(kbRoot)
      b = KbIntent.findBundle(kb).get
    yield (kbRoot, kb, b, intentNamed(b, "0001"))

import KbFixtures.*

// ---------------------------------------------------------------------- parsing

class KbParsingSpec extends Test[Any]:

  "splitFrontmatter" - {
    "returns None when there is no fence" in {
      val (fm, body) = KbStore.splitFrontmatter("# Title\n\nprose\n")
      assert(fm.isEmpty && body.contains("# Title"))
    }
    "separates a normal block" in {
      val (fm, body) = KbStore.splitFrontmatter("---\ntype: Concept\n---\n\n# Title\n")
      assert(fm.contains("type: Concept\n") && body.contains("# Title") && !body.contains("type:"))
    }
    "normalises CRLF" in {
      val (fm, _) = KbStore.splitFrontmatter("---\r\ntype: Concept\r\n---\r\n\r\nbody\r\n")
      assert(fm.contains("type: Concept\n"))
    }
    "treats an unterminated fence as no frontmatter" in {
      val (fm, body) = KbStore.splitFrontmatter("---\ntype: Concept\n\nnever closed\n")
      assert(fm.isEmpty && body.contains("never closed"))
    }
  }

  "parseFrontmatter" - {
    "rejects duplicate keys" in
      assert(KbStore.parseFrontmatter("type: A\ntype: B\n").isLeft)
    "rejects a document that is not a mapping" in
      assert(KbStore.parseFrontmatter("- just\n- a list\n").left.exists(_.contains("expected a mapping")))
    "regression: reads an unquoted date as a string rather than as absent" in {
      // SnakeYAML resolves `2026-07-28` to a java.util.Date. Without explicit handling, every date-valued field —
      // OKF's stale_after, intent's created and state_since — silently read as None, and the checks never fired.
      val fm = KbStore.parseFrontmatter("type: Intent\ncreated: 2026-07-28\n").toOption.get
      assert(fm.str("created").contains("2026-07-28"))
    }
    "keeps timestamp scalars exactly as written, quoted or not" in {
      val fm = KbStore
        .parseFrontmatter(
          "type: Concept\nstale_after: 2026-09-23T10:00:00\nquoted: \"2026-09-23T10:00:00\"\nstate_since: 2026-07-28\n"
        )
        .toOption
        .get
      assert(fm.staleAfter.contains("2026-09-23T10:00:00"), s"got ${fm.values}")
      assert(fm.str("quoted").contains("2026-09-23T10:00:00"))
      assert(fm.str("state_since").contains("2026-07-28"))
    }
    "keeps register dates readable as dates" in {
      val unquoted =
        KbStore.parseFrontmatter("type: Intent\ncreated: 2026-07-28\nstate_since: \"2026-07-29\"\n").toOption.get
      val intent = Intent(KbStore.parseDoc(Path("/kb/0001-x.md"), Path("/kb"), "---\ncreated: 2026-07-28\n---\n"))
      assert(intent.created.contains(LocalDate.parse("2026-07-28")))
      assert(unquoted.str("state_since").contains("2026-07-29"))
      val decision =
        Decision(KbStore.parseDoc(Path("/kb/0001-x.md"), Path("/kb"), "---\ndecided: 2026-07-28\n---\n"), "b")
      assert(decision.decided.contains(LocalDate.parse("2026-07-28")))
    }
    "regression: an unquoted leading-zero id is not octal" in {
      // YAML 1.1 reads `0043` as octal 35, so `superseded_by: 0043` silently named record 0035.
      val fm = KbStore.parseFrontmatter("type: Intent\nsuperseded_by: 0043\nstale_after_days: 60\n").toOption.get
      assert(fm.supersededBy.contains("0043"), s"got ${fm.values}")
      assert(fm.str("stale_after_days").contains("60"))
    }
    "still reads booleans, so `intent: true` marks a bundle" in {
      val fm = KbStore.parseFrontmatter("intent: true\nbreaking: false\n").toOption.get
      assert(fm.values.get("intent").contains(java.lang.Boolean.TRUE))
      assert(fm.values.get("breaking").contains(java.lang.Boolean.FALSE))
    }
    "reads tags and nested sources" in {
      val fm = KbStore
        .parseFrontmatter("type: Concept\ntags: [a, b]\nsources:\n  - id: s1\n    resource: https://example.com/x.md\n")
        .toOption
        .get
      assert(fm.tags == List("a", "b"))
      assert(fm.sources.size == 1 && fm.sources.head.id.contains("s1"))
      assert(fm.sources.head.resource == "https://example.com/x.md")
    }
  }

  "markdown" - {
    "reports link line numbers offset past the frontmatter" in {
      val links = KbStore.extractLinks("intro\n\n[one](/a.md) and [two](https://x)\n", frontmatterLines = 5)
      assert(links.map(_.dest) == Seq("/a.md", "https://x"))
      assert(links.head.line == 8)
      assert(links.head.isBundleRelative && links(1).isExternal)
    }
    "ignores links inside fenced code" in {
      val links = KbStore.extractLinks("```\n[not a link](/nope.md)\n```\n\n[real](/yes.md)\n", 0)
      assert(links.map(_.dest) == Seq("/yes.md"))
    }
    "regression: a footnote is not a link, and a link inside one still is" in {
      // Plain CommonMark reads `[^spec]: SPEC` as a link reference definition, so `[^spec]` was a broken link to SPEC.
      val links =
        KbStore.extractLinks("A claim.[^spec] Another.[^doc]\n\n[^spec]: SPEC\n[^doc]: See [doc](/doc.md).\n", 0)
      assert(links.map(_.dest) == Seq("/doc.md"), s"got $links")
    }
    "skips headings inside fenced code" in {
      val hs = KbIndex.headings("# Real\n\n```bash\n# just a shell comment\n```\n\n## Also real\n")
      assert(hs.map(_._2) == Seq("Real", "Also real"))
    }
  }

// ------------------------------------------------------------------------ paths

class KbPathsSpec extends Test[Any]:

  "native path conversion" - {
    "round-trips an absolute path on the current platform (regression)" in {
      val native = java.nio.file.Path.of(sys.props("user.dir")).toAbsolutePath.normalize()
      assert(KbPath.toNio(Path(native.toString)) == native)
    }
  }

  "segmentsUnder" - {
    "relativises a path below the base" in
      assert(KbPath.segmentsUnder(Path("/a/b/c/d.md"), Path("/a/b")).contains(Seq("c", "d.md")))
    "refuses an unrelated path" in
      assert(KbPath.segmentsUnder(Path("/x/y"), Path("/a/b")).isEmpty)
    "isUnder agrees" in
      assert(KbPath.isUnder(Path("/a/b/c"), Path("/a/b")) && !KbPath.isUnder(Path("/x"), Path("/a/b")))
  }

  "DocRef" - {
    "parses bundle:path" in
      assert(DocRef.parse("morphir/morphir-scala:/x.md").contains(DocRef("morphir/morphir-scala", "/x.md")))
    "rejects a missing colon" in assert(DocRef.parse("no-colon").isEmpty)
    "rejects a path that is not bundle-relative" in assert(DocRef.parse("bundle:relative.md").isEmpty)
    "rejects a Package URL — the two schemes are deliberately distinct" in
      assert(DocRef.parse("pkg:maven/org/x@1.0").isEmpty)
  }

  "vocabulary" - {
    "parses hyphenated states" in assert(IntentState.parse("in-progress").contains(IntentState.InProgress))
    "rejects an unknown state" in assert(IntentState.parse("nonsense").isEmpty)
    "knows which states are terminal" in assert(IntentState.Released.isTerminal && !IntentState.Backlog.isTerminal)
    "never treats Backlog as active — a backlog is meant to sit" in assert(!IntentState.Backlog.isActive)
    "carries the user-visible tier on the kind" in {
      assert(IntentKind.parse("feature").exists(_.userVisible))
      assert(IntentKind.parse("build").exists(!_.userVisible))
    }
    "slugifies to kebab-case" in assert(KbScaffold.slugify("  Release Labels, v2! ") == "release-labels-v2")
  }

// --------------------------------------------------------------------- scaffold

class KbScaffoldSpec extends Test[Any]:

  "frontmatter editing" - {
    "regression: appends after a trailing block rather than inside it" in
      Path.run {
        // Anchoring on "the last top-level line" put the new key between `sources:` and its children, corrupting the
        // YAML and the provenance with it. Found by review, not by manual checking.
        for
          dir <- scratch("setkeys")
          f = dir / "doc.md"
          _ <- f.write(
            "---\ntype: Intent\nstate: Backlog\nsources:\n  - id: s1\n    resource: https://x/y.md\n---\n\nbody\n"
          )
          _    <- KbIntentEdit.setKeys(f, Seq("capability" -> Some("demo:/cap.md")))
          text <- f.read
        yield
          val fm = KbStore.parseFrontmatter(KbStore.splitFrontmatter(text)._1.getOrElse("")).toOption
          assert(fm.isDefined, s"frontmatter no longer parses:\n$text")
          assert(fm.get.str("capability").contains("demo:/cap.md"))
          assert(fm.get.sources.size == 1 && fm.get.sources.head.resource == "https://x/y.md")
      }
    "replaces an existing key in place and leaves the body alone" in
      Path.run {
        for
          dir <- scratch("setkeys2")
          f = dir / "doc.md"
          _    <- f.write("---\ntype: Intent\nstate: Backlog\n---\n\n# Body\n\nprose\n")
          _    <- KbIntentEdit.setKeys(f, Seq("state" -> Some("Released")))
          text <- f.read
        yield assert(text.contains("state: Released") && !text.contains("state: Backlog") && text.contains("# Body"))
      }
  }

  "add-concept" - {
    "regression: refuses a path that escapes the bundle" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb     <- KbStore.load(kbRoot)
          b = kb.bundle("demo").get
          res <-
            KbScaffold.addConcept(b, "../escaped.md", "Concept", "X", "Y.", Nil, None, Nil, "Orientation", None, today)
          leaked <- (kbRoot / "bundles" / "escaped.md").exists
        yield
          assert(res.left.exists(_.contains("must stay inside the bundle")), s"expected refusal, got $res")
          assert(!leaked, "nothing may be written outside the bundle")
      }
    "refuses the reserved OKF filenames" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb     <- KbStore.load(kbRoot)
        b = kb.bundle("demo").get
        res <- KbScaffold.addConcept(b, "index.md", "Concept", "X", "Y.", Nil, None, Nil, "Orientation", None, today)
      yield assert(res.left.exists(_.contains("reserved")))
    }
    "writes the concept and wires up the index and log" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb     <- KbStore.load(kbRoot)
          b = kb.bundle("demo").get
          _ <- KbScaffold.addConcept(
            b,
            "naming.md",
            "Concept",
            "Naming",
            "How things are named.",
            Seq("x"),
            Some("draft"),
            Nil,
            "Orientation",
            None,
            today
          )
          idx     <- b.index.file.read
          log     <- b.log.get.file.read
          concept <- (b.root / "naming.md").read
        yield
          assert(idx.contains("[Naming](/naming.md) - How things are named."), "index entry mirrors the description")
          assert(log.contains("**Creation**"))
          assert(concept.contains("type: Concept") && concept.contains("status: draft"))
      }
  }

  "log entries" - {
    "create a date section once, then append within it" in
      Path.run {
        for
          dir <- scratch("log")
          f = dir / "log.md"
          _    <- f.write("# Log\n")
          _    <- KbScaffold.appendLogEntry(f, today, "**Creation**: one.")
          _    <- KbScaffold.appendLogEntry(f, today, "**Update**: two.")
          text <- f.read
        yield
          assert(text.linesIterator.count(_.startsWith(s"## $today")) == 1, "one date heading, not two")
          assert(text.contains("* **Creation**: one.") && text.contains("* **Update**: two."))
      }
  }

// ----------------------------------------------------------------------- intent

class KbIntentSpec extends Test[Any]:

  "discovery" - {
    "finds the intent bundle by its marker, not by its path" in {
      for
        kbRoot <- fixture(withIntent = true)
        kb     <- KbStore.load(kbRoot)
      yield
        val b = KbIntent.findBundle(kb)
        assert(b.isDefined, "intent bundle not found")
        val cfg = KbIntent.config(b.get)
        assert(cfg.system.contains("pkg:pypi/demo"))
        assert(cfg.capabilityBundle.contains("demo") && cfg.staleAfterDays == 60)
    }
    "allocates ids sequentially" in {
      for (_, _, b, _) <- withOneIntent("First", IntentKind.Feature)
      yield
        assert(KbIntent.nextId(b).show == "0002")
        assert(intentNamed(b, "1").id == "0001", "findable by bare number")
    }
  }

  "releasing" - {
    "demands a capability for user-visible kinds" in {
      for
        (_, kb, b, i) <- withOneIntent("Feature work", IntentKind.Feature)
        res           <- KbIntentEdit.transition(kb, b, i, KbIntentEdit.Transition(IntentState.Released), today)
      yield assert(res.left.exists(_.contains("needs --capability")), s"expected refusal, got $res")
    }
    "rejects a malformed capability reference" in {
      for
        (_, kb, b, i) <- withOneIntent("Feature work", IntentKind.Feature)
        res           <- KbIntentEdit.transition(
          kb,
          b,
          i,
          KbIntentEdit.Transition(IntentState.Released, capability = Some("nope")),
          today
        )
      yield assert(res.left.exists(_.contains("is not `bundle-label:/path.md`")), s"expected refusal, got $res")
    }
    "rejects a capability reference that resolves to nothing" in {
      for
        (_, kb, b, i) <- withOneIntent("Feature work", IntentKind.Feature)
        res           <- KbIntentEdit.transition(
          kb,
          b,
          i,
          KbIntentEdit.Transition(IntentState.Released, capability = Some("demo:/missing.md")),
          today
        )
      yield assert(res.left.exists(_.contains("names no concept")), s"expected refusal, got $res")
    }
    "needs no capability for internal kinds" in {
      // Internal work often changes nothing a reader of the knowledge base needs to know; inventing a document for
      // "added three release labels" would be exactly the noise the design avoids. See decision 0001 in kb/bundles/morphir/morphir-scala/decisions/.
      for
        (_, kb, b, i) <- withOneIntent("Build work", IntentKind.Build)
        res           <- KbIntentEdit.transition(kb, b, i, KbIntentEdit.Transition(IntentState.Released), today)
      yield assert(res.isRight, s"internal kinds may release without a capability, got $res")
    }
  }

  "other terminal states" - {
    "cancelling demands a reason" in {
      for
        (_, kb, b, i) <- withOneIntent("A thing", IntentKind.Feature)
        res           <- KbIntentEdit.transition(kb, b, i, KbIntentEdit.Transition(IntentState.Cancelled), today)
      yield assert(res.left.exists(_.contains("needs --reason")), s"expected refusal, got $res")
    }
    "superseding demands a successor that exists" in {
      for
        (_, kb, b, i) <- withOneIntent("A thing", IntentKind.Feature)
        res           <- KbIntentEdit.transition(
          kb,
          b,
          i,
          KbIntentEdit.Transition(IntentState.Superseded, supersededBy = Some("0099")),
          today
        )
      yield assert(res.left.exists(_.contains("no intent")), s"expected refusal, got $res")
    }
  }

  "superseding" - {

    /** An intent bundle holding 0001 "Old" and 0002 "New", with `extra` set on 0001. */
    def oldAndNew(extra: (String, String)*): (Kb, Bundle, Intent) < (Sync & Abort[Throwable]) =
      for
        (kbRoot, _, b0, i) <- withOneIntent("Old", IntentKind.Feature)
        _  <- KbIntentEdit.create(b0, "New", "Something else.", IntentKind.Feature, false, None, Nil, today)
        _  <- KbIntentEdit.setKeys(i.doc.file, extra.map((k, v) => k -> Some(v)))
        kb <- KbStore.load(kbRoot)
        b = KbIntent.findBundle(kb).get
      yield (kb, b, intentNamed(b, "0001"))

    def supersessionFindings(extra: (String, String)*): Seq[Finding] < (Async & Abort[Throwable]) =
      oldAndNew(extra*).map((kb, _, _) =>
        intentFindings(kb).map(_.filter(f => f.check.contains("supersede") && f.path.contains("0001-old")))
      )

    "writes the successor's path and status: deprecated" in
      Path.run {
        for
          (_, b, i) <- oldAndNew()
          kb0       <- KbStore.load(Path(b.root.parts.dropRight(2)*))
          res       <- KbIntentEdit.transition(
            kb0,
            b,
            i,
            KbIntentEdit.Transition(IntentState.Superseded, supersededBy = Some("0002")),
            today
          )
          text     <- i.doc.file.read
          kb       <- KbStore.load(kb0.root)
          findings <- intentFindings(kb)
        yield
          assert(res.isRight, s"got $res")
          assert(text.contains("\nstatus: deprecated\n") && text.contains("\nsuperseded_by: /0002-new.md\n"), text)
          assert(!findings.exists(_.severity == Severity.Error), s"got ${findings.map(_.check)}")
      }
    "takes both keys away again when the intent is revived" in
      Path.run {
        for
          (kb, b, i) <- oldAndNew("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> "/0002-new.md")
          _          <- KbIntentEdit.transition(kb, b, i, KbIntentEdit.Transition(IntentState.Backlog), today)
          text       <- i.doc.file.read
        yield assert(!text.contains("status:") && !text.contains("superseded_by:"), text)
      }
    "refuses an id that two intents share, because it writes one file's path" in
      Path.run {
        for
          (kb0, b0, i) <- oldAndNew()
          _            <- (b0.root / "0002-other.md").write("---\ntype: Intent\ntitle: Other\n---\n")
          kb           <- KbStore.load(kb0.root)
          b = KbIntent.findBundle(kb).get
          byId <- KbIntentEdit.transition(
            kb,
            b,
            i,
            KbIntentEdit.Transition(IntentState.Superseded, supersededBy = Some("0002")),
            today
          )
          bySlug <- KbIntentEdit.transition(
            kb,
            b,
            i,
            KbIntentEdit.Transition(IntentState.Superseded, supersededBy = Some("0002-other")),
            today
          )
          text <- i.doc.file.read
        yield
          assert(byId.left.exists(e => e.contains("0002-new") && e.contains("0002-other")), s"got $byId")
          assert(bySlug.isRight && text.contains("superseded_by: /0002-other.md"), s"got $bySlug")
      }
    "accepts a path to the successor, bundle-rooted or relative" in {
      for
        rooted <-
          supersessionFindings("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> "/0002-new.md")
        relative <-
          supersessionFindings("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> "0002-new.md")
      yield assert(rooted.isEmpty && relative.isEmpty, s"got $rooted and $relative")
    }
    "requires status: deprecated, in any state" in {
      for
        superseded <- supersessionFindings("state" -> "Superseded", "superseded_by" -> "/0002-new.md")
        backlog    <- supersessionFindings("superseded_by" -> "/0002-new.md")
      yield Seq(superseded, backlog).foreach { found =>
        assert(
          found.map(f => f.check -> f.severity) == Seq("superseded-by-not-deprecated" -> Severity.Error),
          s"got $found"
        )
        assert(found.head.message.contains("`superseded_by` has a meaning only with `status: deprecated`"))
      }
    }
    "rejects a path that names no intent" in
      Kyo.foreachDiscard(Chunk("/0099-missing.md", "/index.md", "https://example.com/0002-new.md")) { path =>
        supersessionFindings("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> path).map { found =>
          assert(
            found.map(f => f.check -> f.severity) == Seq("intent-superseded-unknown" -> Severity.Error),
            s"for $path, got $found"
          )
        }
      }
    "accepts a legacy id, quoted or not, with a warning that gives the path" in
      Kyo.foreachDiscard(Chunk("0002", "\"0002\"", "2")) { id =>
        supersessionFindings("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> id).map { found =>
          assert(
            found.map(f => f.check -> f.severity) == Seq("superseded-by-id" -> Severity.Warn),
            s"for $id, got $found"
          )
          assert(found.head.message.contains("superseded_by: /0002-new.md"), found.head.message)
        }
      }
    "still checks a legacy id against the records" in {
      for found <- supersessionFindings("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> "0099")
      yield assert(found.map(_.check) == Seq("intent-superseded-unknown"), s"got $found")
    }
    "regression: an unquoted id with only octal digits names its own record" in
      // 0010 is octal 8. Read that way it named record 0008, or nothing.
      Path.run {
        for
          (kb0, b0, i) <- oldAndNew("state" -> "Superseded", "status" -> "deprecated", "superseded_by" -> "0010")
          _            <- (b0.root / "0010-ten.md").write("---\ntype: Intent\ntitle: Ten\n---\n")
          _            <- (b0.root / "0008-eight.md").write("---\ntype: Intent\ntitle: Eight\n---\n")
          kb           <- KbStore.load(kb0.root)
          all          <- intentFindings(kb)
          found = all.filter(_.check == "superseded-by-id")
        yield assert(found.size == 1 && found.head.message.contains("/0010-ten.md"), s"got $found")
      }
  }

  "check" - {
    "reports a released intent with no capability" in {
      for
        (kbRoot, _, _, i) <- withOneIntent("Stuck", IntentKind.Feature)
        // Hand-edited into an impossible state, to exercise the checker rather than the transition guard.
        _        <- KbIntentEdit.setKeys(i.doc.file, Seq("state" -> Some("Released")))
        kb       <- KbStore.load(kbRoot)
        findings <- intentFindings(kb)
      yield assert(
        findings.exists(f => f.check == "intent-released-no-capability" && f.severity == Severity.Error),
        s"got ${findings.map(_.check)}"
      )
    }
    "warns when active work has not moved" in {
      for
        (kbRoot, _, _, i) <- withOneIntent("Stuck", IntentKind.Feature)
        _  <- KbIntentEdit.setKeys(i.doc.file, Seq("state" -> Some("Refinement"), "state_since" -> Some("2026-01-01")))
        kb <- KbStore.load(kbRoot)
        findings <- intentFindings(kb)
      yield assert(
        findings.exists(f => f.check == "intent-stale" && f.severity == Severity.Warn),
        s"got ${findings.map(_.check)}"
      )
    }
    "never calls a backlog item stale" in {
      for
        (kbRoot, _, _, i) <- withOneIntent("Waiting", IntentKind.Feature)
        _                 <- KbIntentEdit.setKeys(i.doc.file, Seq("state_since" -> Some("2026-01-01")))
        kb                <- KbStore.load(kbRoot)
        findings          <- intentFindings(kb)
      yield assert(!findings.exists(_.check == "intent-stale"))
    }
  }

  "generated index" - {
    "groups by state and keeps the preamble" in
      Path.run {
        for
          (_, _, b, _) <- withOneIntent("Open thing", IntentKind.Feature)
          _            <- KbIntentEdit.generateIndex(b, today)
          text         <- b.index.file.read
        yield
          assert(text.contains(KbIntent.Marker), "marker retained")
          assert(text.contains("## Backlog (1)"), "grouped heading with a count")
          assert(text.contains("- Something."), "entry description is verbatim")
          // Flags belong in the link text, never after the description — otherwise kb check sees drift.
          assert(!text.contains("- Something. _("), "no flags appended after the description")
      }
  }

// ------------------------------------------------------------------------ check

class KbCheckSpec extends Test[Any]:

  "links" - {
    "report as an error, and downgrade under --allow-dangling" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _  <- KbScaffold.addConcept(b0, "a.md", "Concept", "A", "First.", Nil, None, Nil, "Orientation", None, today)
          _  <- (b0.root / "a.md").read.map(t => (b0.root / "a.md").write(t + "\nSee [missing](/gone.md).\n"))
          kb <- KbStore.load(kbRoot)
          strict  <- KbCheck.run(kb, None, now)
          lenient <- KbCheck.run(kb, None, now, allowDangling = true)
        yield
          assert(
            strict.exists(f => f.check == "link-broken" && f.severity == Severity.Error),
            s"got ${strict.map(_.check)}"
          )
          assert(
            lenient.exists(f => f.check == "link-broken" && f.severity == Severity.Warn),
            "downgraded, not suppressed"
          )
      }
  }

  "concepts" - {
    "report a missing type, and nothing else, because such a file is not a concept" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _        <- (b0.root / "orphan.md").write("---\ntitle: Orphan\n---\n\nNo type, nobody links to it.\n")
          kb       <- KbStore.load(kbRoot)
          findings <- KbCheck.run(kb, None, now)
        yield
          val found = findings.filter(_.path.endsWith("orphan.md"))
          assert(found.map(f => f.check -> f.severity) == Seq("concept-missing-type" -> Severity.Error), s"got $found")
      }
  }

  "figures" - {
    "numbered captions in order pass; missing and out-of-order captions are flagged" in
      Path.run {
        val good =
          "---\ntype: Concept\ntitle: G\ndescription: Good figures.\n---\n\nIntro, see Figure 1.\n\n" +
            "```mermaid\nflowchart LR\n  a --> b\n```\n\n**Figure 1:** a feeds b.\n\n" +
            "![alt text](pic.svg)\n\nFigure 2: the picture.\n"
        val bad =
          "---\ntype: Concept\ntitle: B\ndescription: Bad figures.\n---\n\n" +
            "```mermaid\nflowchart LR\n  a --> b\n```\n\nNot a caption.\n\n" +
            "```mermaid\nflowchart LR\n  b --> c\n```\n\n**Figure 5:** wrong number.\n"
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _        <- (b0.root / "good.md").write(good)
          _        <- (b0.root / "bad.md").write(bad)
          kb       <- KbStore.load(kbRoot)
          findings <- KbCheck.run(kb, None, now)
        yield
          val figs = findings.filter(_.check.startsWith("figure-"))
          assert(!figs.exists(_.path.endsWith("good.md")), s"good.md must be clean, got ${figs.map(_.check)}")
          assert(
            figs.exists(f => f.path.endsWith("bad.md") && f.check == "figure-caption-missing"),
            "uncaptioned figure flagged"
          )
          assert(
            figs.exists(f => f.path.endsWith("bad.md") && f.check == "figure-number-out-of-sequence"),
            "misnumbered figure flagged"
          )
      }
    "regression: non-mermaid code fences and their contents are not figures" in
      Path.run {
        val doc =
          "---\ntype: Concept\ntitle: C\ndescription: Code only.\n---\n\n" +
            "```scala\nval image = \"![not a figure](x.png)\"\n```\n\nProse, not a caption.\n\n" +
            "```text\n```mermaid is mentioned here\n```\n"
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _        <- (b0.root / "code.md").write(doc)
          kb       <- KbStore.load(kbRoot)
          findings <- KbCheck.run(kb, None, now)
        yield assert(
          !findings.exists(f => f.check.startsWith("figure-") && f.path.endsWith("code.md")),
          s"code fences must not count as figures, got ${findings.filter(_.check.startsWith("figure-")).map(_.check)}"
        )
      }
  }

  "stale_after" - {
    def checks(staleAfter: String, at: String): Seq[String] < (Async & Abort[Throwable]) =
      withFiles("a.md" -> s"---\ntype: T\ntitle: A\ndescription: B.\nstale_after: $staleAfter\n---\n\nBody.\n")
        .map(KbCheck.run(_, None, java.time.Instant.parse(at)))
        .map(_.filter(f => f.check.startsWith("stale-after") && f.severity == Severity.Warn).map(_.check))

    /** Each value of `stale_after` with an instant and the checks that it must give then. */
    def expect(cases: (String, String, Seq[String])*)(using AssertScope): Unit < (Async & Abort[Throwable]) =
      Kyo.foreachDiscard(Chunk.from(cases))((value, at, expected) =>
        checks(value, at).map(found => assert(found == expected, s"for `$value` at $at, got $found"))
      )

    val passed    = Seq("stale-after-passed")
    val malformed = Seq("stale-after-malformed")

    "a date-only value is the start of that day in UTC, quoted or not" in
      expect(
        ("2026-10-05", "2026-12-01T00:00:00Z", passed),
        ("2026-10-05", "2026-10-04T23:59:59Z", Nil),
        ("\"2026-10-05\"", "2026-10-05T00:00:00Z", passed)
      )
    "an unquoted date-time without an offset is malformed, and is not read as UTC" in
      expect(("2026-09-23T10:00:00", "2026-12-01T00:00:00Z", malformed))
    "passes exactly at the instant it names" in
      expect(
        ("\"2026-12-01T15:00:00Z\"", "2026-12-01T14:59:59Z", Nil),
        ("\"2026-12-01T15:00:00Z\"", "2026-12-01T15:00:00Z", passed)
      )
    "is measured at --now, else at the start of the --date day in UTC, else at the clock" in {
      val clock = java.time.Instant.parse("2030-01-01T00:00:00Z")
      val noon  = java.time.Instant.parse("2026-12-01T12:00:00Z")
      assert(KbCheck.resolveNow(Some("2026-12-01T12:00:00Z"), Some("2026-10-05"), clock) == Right(noon))
      assert(KbCheck.resolveNow(
        None,
        Some("2026-12-01"),
        clock
      ) == Right(java.time.Instant.parse("2026-12-01T00:00:00Z")))
      assert(KbCheck.resolveNow(None, None, clock) == Right(clock))
      assert(KbCheck.resolveNow(Some("2026-12-01T12:00:00"), None, clock).isLeft, "an instant needs an offset")
      assert(KbCheck.resolveNow(None, Some("2026-02-30"), clock).isLeft)
    }
    "an offset is applied" in
      expect(
        ("2026-12-01T15:00:00+02:00", "2026-12-01T12:59:59Z", Nil),
        ("2026-12-01T15:00:00+02:00", "2026-12-01T13:00:00Z", passed)
      )
    "forms outside RFC 3339 are malformed" in
      expect(
        Seq("soon", "2026-02-30", "2026-12-01T15:00Z", "\"2026-12-01 15:00:00Z\"", "2026", "[2026-12-01]")
          .map(value => (value, "2026-01-01T00:00:00Z", malformed))*
      )
    "an empty value is the same as an absent key" in
      expect(Seq("", "\"\"", "null", "[]").map(value => (value, "2026-12-01T00:00:00Z", Seq.empty[String]))*)
  }

  "files OKF gives no frontmatter, or skips" - {
    "a log.md with frontmatter is an error at every level" in {
      val text = "---\ntitle: Log\n---\n\n# Log\n"
      for findings <- findingsFor("log.md" -> text, "sub/log.md" -> text)
      yield
        val found = findings.filter(_.check == "log-has-frontmatter")
        assert(found.map(_.path) == Seq("kb/bundles/demo/log.md", "kb/bundles/demo/sub/log.md"), s"got $found")
        assert(found.forall(_.severity == Severity.Error))
    }
    "a log.md without frontmatter is accepted" in {
      for findings <- findingsFor("sub/log.md" -> "# Log\n")
      yield assert(!findings.exists(_.path.endsWith("log.md")), s"got $findings")
    }
    "a README.md is an error, as repository policy" in {
      for findings <- findingsFor("README.md" -> "# Read me\n")
      yield
        val found = findings.filter(_.check == "readme-in-bundle")
        assert(found.map(_.severity) == Seq(Severity.Error), s"got $findings")
        assert(found.head.message.contains("OKF consumers skip it") && found.head.message.contains("repository policy"))
        assert(found.head.hint.exists(_.contains("index.md")))
    }
    "an authored file without frontmatter is an error, as repository policy" in {
      for findings <- findingsFor("notes.md" -> "# Notes\n")
      yield
        val found = findings.filter(_.check == "concept-no-frontmatter")
        assert(found.map(_.severity) == Seq(Severity.Error), s"got $findings")
        assert(found.head.message.contains("OKF consumers skip it") && found.head.message.contains("repository policy"))
    }
  }

  "frontmatter keys" - {
    def unknown(frontmatter: String): Seq[Finding] < (Async & Abort[Throwable]) =
      findingsFor("a.md" -> s"---\n$frontmatter---\n\nBody.\n").map(_.filter(_.check == "frontmatter-unknown-key"))

    "every key that OKF v0.3 defines for a concept is recognized" in
      unknown(
        "type: T\nstatus: deprecated\nsuperseded_by: /new.md\nusage_window: { from: \"2026-06-01\", to: \"2026-06-30\" }\n"
      ).map(found => assert(found.isEmpty, s"got $found"))
    "the keys of the registers and of a mirror are recognized" in
      unknown("type: T\nstate_since: 2026-07-28\ndecided: 2026-07-28\nsupersedes: []\nkb_upstream: docs/a.md\n")
        .map(found => assert(found.isEmpty, s"got $found"))
    "an extension key is recognized" in
      unknown("type: T\nx-morphir-owner: team:kb\n").map(found => assert(found.isEmpty, s"got $found"))
    "any other key is reported at info level" in
      unknown("type: T\nowner: someone\n").map { found =>
        assert(found.map(_.severity) == Seq(Severity.Info), s"got $found")
        assert(found.head.message.contains("the key `owner` is not in the OKF or profile vocabulary"))
      }
    "a key of the bundle metadata is not a key of a concept" in
      unknown("type: T\nlicense: MIT\n").map(found =>
        assert(found.map(_.message).exists(_.contains("`license`")), s"got $found")
      )
  }

  "index drift" - {
    "is detected, and repaired by refresh" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _ <- KbScaffold.addConcept(
            b0,
            "a.md",
            "Concept",
            "A",
            "The real description.",
            Nil,
            None,
            Nil,
            "Orientation",
            None,
            today
          )
          _       <- b0.index.file.read.map(t => b0.index.file.write(t.replace("The real description.", "stale text")))
          kb      <- KbStore.load(kbRoot)
          before  <- KbCheck.run(kb, None, now)
          actions <- KbRefresh.refreshMarkdown(kb, addMissing = false, section = "Orientation", dryRun = false)
          kb2     <- KbStore.load(kbRoot)
          after   <- KbCheck.run(kb2, None, now)
        yield
          assert(before.exists(_.check == "index-description-drift"), "drift detected")
          assert(actions.exists(_.kind == RefreshKind.DescriptionFixed), "refresh reports the fix")
          assert(!after.exists(_.check == "index-description-drift"), "drift gone after refresh")
      }
    "a dry run reports without writing" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _ <- KbScaffold.addConcept(
            b0,
            "a.md",
            "Concept",
            "A",
            "Real description.",
            Nil,
            None,
            Nil,
            "Orientation",
            None,
            today
          )
          _       <- b0.index.file.read.map(t => b0.index.file.write(t.replace("Real description.", "stale")))
          kb      <- KbStore.load(kbRoot)
          before  <- b0.index.file.read
          actions <- KbRefresh.refreshMarkdown(kb, addMissing = false, section = "Orientation", dryRun = true)
          after   <- b0.index.file.read
        yield assert(actions.nonEmpty && after == before, "dry run must not write")
      }
  }

// ------------------------------------------------------------------------ index

class KbIndexSpec extends Test[Any]:

  "building" - {
    "records documents, links and frontmatter facets" in {
      for
        (kbRoot, _, _, _) <- withOneIntent("Indexed thing", IntentKind.Feature)
        kb                <- KbStore.load(kbRoot)
        db = kbRoot / "index.db"
        stats <- KbIndex.build(kb, db)
        rows  <- KbIndex.query(db, "SELECT state, kind FROM v_intent")
      yield
        assert(stats.docs > 0, "documents indexed")
        val r = rows.toOption.get
        assert(r.rows.size == 1, s"one intent row, got ${r.rows.size}")
        assert(r.rows.head.head.contains("Backlog"), "state pivoted out of the generic frontmatter table")
        assert(r.rows.head(1).contains("feature"), "kind pivoted")
    }
  }

  "querying" - {
    "refuses anything that is not read-only" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb     <- KbStore.load(kbRoot)
        db = kbRoot / "index.db"
        _   <- KbIndex.build(kb, db)
        res <- KbIndex.query(db, "DELETE FROM doc")
      yield assert(res.left.exists(_.contains("read-only")), s"expected refusal, got $res")
    }
  }

  "staleness" - {
    "regression: notices a document deleted since the build" in
      Path.run {
        // Staleness compared modification times, and a deleted file has none — so the index kept serving a document
        // that no longer existed, and `refresh db` skipped the rebuild. Found by review.
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _ <- KbScaffold.addConcept(
            b0,
            "doomed.md",
            "Concept",
            "Doomed",
            "About to go.",
            Nil,
            None,
            Nil,
            "Orientation",
            None,
            today
          )
          kb <- KbStore.load(kbRoot)
          db = kbRoot / "index.db"
          _     <- KbIndex.build(kb, db)
          fresh <- KbIndex.status(db, kb)
          _     <- (b0.root / "doomed.md").remove
          kb2   <- KbStore.load(kbRoot)
          after <- KbIndex.status(db, kb2)
        yield
          assert(fresh.toOption.get._3.isEmpty, "fresh immediately after building")
          assert(after.toOption.get._3.exists(_.contains("removed since")), s"got ${after.toOption.get._3}")
      }
  }

// ------------------------------------------------------------------------- sync

/**
 * The vendoring engine, and above all its one load-bearing invariant.
 *
 * `project(inject(bytes)) == bytes` is what makes an export safe. If it slips, the knowledge base silently rewrites
 * somebody else's repository — so the corpus below is deliberately hostile: CRLF, nested YAML blocks, fractional
 * numbers, `---` in the body, and no frontmatter at all.
 */
class KbSyncSpec extends Test[Any]:

  /** Documents that have all previously been plausible ways to break the projection. */
  private val corpus: Seq[(String, String)] = Seq(
    "plain frontmatter"     -> "---\ntitle: Types\ndescription: The type system\n---\n\n# Types\n\nProse.\n",
    "no frontmatter at all" -> "# Agents\n\nA working agreement.\n",
    "CRLF throughout"       -> "---\r\ntitle: Types\r\n---\r\n\r\n# Types\r\n",
    "nested block" -> "---\ntitle: IR v4\nstatus: partial\ntracking:\n  beads: [morphir-8fx]\n  github_issues: [398]\n---\n\nBody.\n",
    "fractional sidebar_position" -> "---\ntitle: Attributes\nsidebar_position: 2.5\n---\n\nBody.\n",
    "body contains a fence"       -> "---\ntitle: X\n---\n\nBefore.\n\n---\n\nAfter.\n",
    "empty frontmatter block"     -> "---\n---\n\nBody.\n",
    "no trailing newline"         -> "---\ntitle: X\n---\n\nBody without a newline",
    "unterminated frontmatter"    -> "---\ntitle: never closed\n\n# Body\n"
  )

  private val keys = Seq("type" -> "Specification Source", "kb_upstream" -> "docs/spec/draft/types.md")

  "the round-trip invariant" - {
    corpus.foreach { (label, text) =>
      s"survives $label" in {
        val injected = KbSync.inject(text, keys)
        assert(KbSync.project(injected) == Right(text), s"round-trip changed the bytes for $label")
      }
    }
    "injects keys that actually parse as YAML" in {
      val injected = KbSync.inject(corpus.head._2, keys)
      val fm       = KbSync.split(injected).flatMap(s => KbStore.parseFrontmatter(s.fm).toOption).get
      assert(fm.`type`.contains("Specification Source"), s"got ${fm.`type`}")
      assert(fm.title.contains("Types"), "upstream's own keys must survive injection")
    }
    "leaves a document that was never injected alone" in
      assert(KbSync.project(corpus.head._2) == Right(corpus.head._2))
    "removes the whole block when upstream had no frontmatter" in {
      val injected = KbSync.inject("# Agents\n\nProse.\n", keys)
      assert(injected.startsWith("---\n"), "a block is added to carry the keys")
      assert(KbSync.project(injected) == Right("# Agents\n\nProse.\n"))
    }
    "refuses a damaged fence rather than guessing" in {
      val broken = "---\ntitle: X\n# kb:begin\ntype: Y\n---\n\nBody.\n"
      assert(KbSync.project(broken).isLeft, "an unclosed fence must not silently export")
    }
  }

  "injectedKeys" - {
    "supplies title and description only when upstream omits them" in {
      val m        = KbSync.parseManifest("upstream:\n  repo: acme/spec\nmappings:\n  - docs/**\n").toOption.get
      val withBoth = KbSync.injectedKeys(m, "docs/a.md", "---\ntitle: A\ndescription: B\n---\n")
      val without  = KbSync.injectedKeys(m, "docs/some-file.md", "# No frontmatter\n")
      assert(withBoth.map(_._1) == Seq("type", "kb_upstream"), s"got ${withBoth.map(_._1)}")
      assert(without.map(_._1) == Seq("type", "title", "description", "kb_upstream"), s"got ${without.map(_._1)}")
      assert(without.toMap.get("title").contains("Some File"), s"got ${without.toMap.get("title")}")
    }
  }

  "re-injection" - {
    val manifest = KbSync.parseManifest(
      "upstream:\n  repo: acme/spec\nmappings:\n  - \"docs/**\"\ntype_map:\n  \"docs/**\": Design Source\n"
    ).toOption.get

    "rewrites the keys the injection owns" in {
      val before = KbSync.inject("---\ntitle: Types\ndescription: The types.\n---\n\n# Types\n", keys)
      val after  = KbSync.reinjected(manifest, "docs/types.md", before).toOption.get
      assert(after.contains("type: Design Source"), s"got: $after")
      assert(!after.contains("Specification Source"), "the old value goes")
      assert(after.contains("title: Types"), "upstream's own keys are outside the fence and untouched")
    }
    "keeps keys a human added inside the fence" in {
      val before = KbSync.inject("---\ntitle: Types\n---\n\n# Types\n", keys)
        .replace("# kb:end", "reviewed_by: us\n# kb:end")
      val after = KbSync.reinjected(manifest, "docs/types.md", before).toOption.get
      assert(after.contains("reviewed_by: us"), s"a hand-added key must survive: $after")
      assert(after.contains("type: Design Source"), "while the generated ones are recomputed")
    }
    "leaves the upstream form exactly as it was" in
      // The whole point: re-injection is a change to our block, never to the bytes an export would send.
      corpus.foreach { (label, text) =>
        val injected = KbSync.inject(text, keys)
        val after    = KbSync.reinjected(manifest, "docs/types.md", injected).toOption.get
        assert(KbSync.project(after) == Right(text), s"round-trip changed the bytes for $label")
      }
    "is idempotent, so a second pull finds nothing to do" in {
      val once = KbSync.reinjected(manifest, "docs/types.md", KbSync.inject(corpus.head._2, keys)).toOption.get
      assert(!KbSync.injectionStale(manifest, "docs/types.md", once), "the first pass settles it")
      assert(KbSync.reinjected(manifest, "docs/types.md", once) == Right(once))
    }
    "gives a fence to a mirrored file that has lost one" in {
      val after = KbSync.reinjected(manifest, "docs/types.md", "---\ntitle: Types\n---\n\n# Types\n").toOption.get
      assert(after.contains("# kb:begin"), s"got: $after")
      assert(after.contains("type: Design Source"))
    }
    "refuses a damaged fence rather than rewriting it" in {
      val broken = "---\ntitle: X\n# kb:begin\ntype: Y\n---\n\nBody.\n"
      assert(KbSync.reinject(broken, keys).isLeft)
      assert(!KbSync.injectionStale(manifest, "docs/types.md", broken), "and it is reported as unreadable, not stale")
    }
    "drops an injected fallback upstream has since supplied itself" in {
      // The file was seeded when upstream had neither key, and upstream has since added both. Keeping ours would
      // leave `title` in the frontmatter twice, which SnakeYAML refuses outright — the document would stop loading.
      val stale =
        "---\ntitle: Types\ndescription: Theirs.\n" +
          "# kb:begin — added by the knowledge base; removed on export\n" +
          "type: Design Source\ntitle: Types\n" +
          "description: \"Upstream source document acme/spec:docs/types.md.\"\n" +
          "kb_upstream: docs/types.md\n# kb:end\n---\n\n# Types\n"
      assert(KbSync.injectionStale(manifest, "docs/types.md", stale), "a duplicated key is staleness by any reading")
      val after = KbSync.reinjected(manifest, "docs/types.md", stale).toOption.get
      assert(after.linesIterator.count(_.startsWith("title: ")) == 1, s"one title, not two: $after")
      assert(!after.contains("Upstream source document"), s"and the fallback description goes with it: $after")
      val fm = KbSync.split(after).flatMap(s => KbStore.parseFrontmatter(s.fm).toOption)
      assert(fm.flatMap(_.description).contains("Theirs."), s"leaving upstream's own: $fm")
    }
  }

  "relative links in mirrored documents" - {
    "regression: a sibling link resolves to an absolute path that exists" in
      Path.run {
        // resolveLink rebuilt the path from a segment list, dropping the leading empty segment of an absolute path
        // along with `.` and `""`. Every relative link then resolved to a relative path that could not exist. Authored
        // concepts link bundle-relative, so nothing noticed until a mirror full of upstream's relative links arrived.
        for
          (kbRoot, _, upstream) <- syncFixture
          _                     <- KbSync.writeBytes(
            upstream / "docs" / "guide.md",
            "---\ntitle: Guide\ndescription: A guide.\n---\n\nSee [types](types.md) and [gone](missing.md).\n".getBytes(
              "UTF-8"
            )
          )
          (_, sb0) <- loadSync(kbRoot)
          result   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _        <- KbSync.writeLock(sb0, result.lock)
          kb       <- KbStore.load(kbRoot)
          b        = kb.bundle("vendored").get
          guide    = b.concepts.find(_.name == "guide.md").get
          resolved = guide.links.flatMap(l => KbStore.resolveLink(guide, l))
          existence <- Kyo.foreach(Chunk.from(resolved))(p => p.exists.map(p -> _))
        yield
          assert(resolved.size == 2, s"got ${resolved.map(KbPath.render)}")
          assert(
            existence.exists((p, ok) => ok && KbPath.render(p).endsWith("/sources/docs/types.md")),
            s"got ${existence.map((p, ok) => KbPath.render(p) -> ok)}"
          )
          assert(
            existence.exists((p, ok) => !ok && KbPath.render(p).endsWith("missing.md")),
            "and a real miss still misses"
          )
      }
  }

  "glob matching" - {
    "** spans directories and also matches zero of them" in {
      assert(KbGlob.matches("docs/**", "docs/spec/draft/types.md"))
      assert(KbGlob.matches("docs/**/x.md", "docs/x.md"), "**/ must match zero directories")
      assert(!KbGlob.matches("docs/**", "wit/types.wit"))
    }
    "* stops at a separator" in {
      assert(KbGlob.matches("website/static/schemas/morphir-*.yaml", "website/static/schemas/morphir-ir-v4.yaml"))
      assert(!KbGlob.matches("docs/*.md", "docs/spec/types.md"))
    }
    "a dot is literal, not any-character" in
      assert(!KbGlob.matches("docs/a.md", "docs/axmd"))
  }

  "the manifest" - {
    "needs a repo and at least one mapping" in {
      assert(KbSync.parseManifest("mappings:\n  - docs/**\n").isLeft, "no upstream.repo")
      assert(KbSync.parseManifest("upstream:\n  repo: a/b\n").isLeft, "no mappings")
    }
    "resolves type by first matching glob, in declaration order" in {
      val m = KbSync.parseManifest(
        "upstream:\n  repo: a/b\nmappings:\n  - docs/**\ntype_map:\n  \"docs/design/**\": Design Source\n  \"docs/**\": Specification Source\n"
      ).toOption.get
      assert(m.typeFor("docs/design/ir/values.md") == "Design Source")
      assert(m.typeFor("docs/spec/types.md") == "Specification Source")
      assert(m.typeFor("wit/x.wit") == "Source Document", "unmatched paths fall back")
    }
    "selects by mapping minus exclusions" in {
      val m = KbSync.parseManifest(
        "upstream:\n  repo: a/b\nmappings:\n  - { from: \"website/**\", exclude: [\"**/*.json\"] }\nexclude:\n  - \"**/big.yaml\"\n"
      ).toOption.get
      assert(m.selects("website/static/schemas/x.yaml"))
      assert(!m.selects("website/static/schemas/x.json"), "mapping-level exclude")
      assert(!m.selects("website/static/schemas/big.yaml"), "manifest-level exclude")
    }
    "refuses a type_map entry naming a type a register owns" in {
      // The live instance: `docs/adr/**` mapped to `Decision Record`, which is exactly what KbDecision discovers by.
      // Upstream's ADRs were pulled into our register and judged against a schema that is not theirs — four errors
      // per file, none fixable from this side.
      val bad = KbSync.parseManifest(
        "upstream:\n  repo: a/b\nmappings:\n  - docs/**\ntype_map:\n  \"docs/adr/**\": Decision Record\n"
      )
      assert(bad.isLeft, "a manifest may not inject a register-owned type")
      assert(bad.left.toOption.exists(_.contains("docs/adr/**")), s"and must say which entry: $bad")
      assert(
        KbSync.parseManifest(
          "upstream:\n  repo: a/b\nmappings:\n  - docs/**\ntype_map:\n  \"docs/adr/**\": Decision Source\n"
        ).isRight,
        "naming what the file *is* stays allowed"
      )
      // Case and surrounding space cannot be used to smuggle one past: the register matches by `equalsIgnoreCase`.
      assert(
        KbSync.parseManifest(
          "upstream:\n  repo: a/b\nmappings:\n  - docs/**\ntype_map:\n  \"docs/adr/**\": \" decision record \"\n"
        ).isLeft,
        "the comparison is the register's own, not a literal one"
      )
    }
    "classifies markdown as a concept and everything else as an asset" in {
      val m = KbSync.parseManifest("upstream:\n  repo: a/b\nmappings:\n  - \"**\"\n").toOption.get
      assert(m.kindOf("docs/x.md") == SyncKind.Concept)
      // .mdx carries JSX, which commonmark has no business parsing.
      assert(m.kindOf("docs/x.mdx") == SyncKind.Asset)
      assert(m.kindOf("schemas/x.yaml") == SyncKind.Asset)
    }
  }

  "the lockfile" - {
    "regression: an unquoted date parses back as a date, not as nothing" in {
      // SnakeYAML resolves `2026-07-28` to a java.util.Date. The accessor only handled String, so `imported_at` read
      // as absent and every pull restamped it — the lockfile and the generated index churned on runs that imported
      // nothing. KbModel's Frontmatter.str carries the same case, for the same reason.
      val lock = SyncLock("abc123", "2026-07-28", Seq(LockEntry("a.md", SyncKind.Concept, "h")))
      val back = KbSync.parseLock(KbSync.renderLock(lock)).toOption.get
      assert(back.importedAt == "2026-07-28", s"got '${back.importedAt}'")
    }
    "leaves the date alone when a pull imports nothing" in {
      for
        (kbRoot, _, upstream) <- syncFixture
        (_, sb0)              <- loadSync(kbRoot)
        first   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
        _       <- KbSync.writeLock(sb0, first.lock)
        (_, sb) <- loadSync(kbRoot)
        later = today.plusDays(30)
        again   <- KbSync.pull(sb, upstream, "deadbeef", later, dryRun = false, theirs = false, prune = false)
        written <- KbSync.writeLock(sb, again.lock)
      yield
        assert(again.actions.isEmpty, s"the second pull imports nothing: ${again.actions}")
        assert(written.importedAt == today.toString, s"so the date holds: got ${written.importedAt}")
    }
    "round-trips through render and parse" in {
      val lock = SyncLock(
        "abc123",
        "2026-07-28",
        Seq(
          LockEntry("docs/b.md", SyncKind.Concept, "hash-b"),
          LockEntry("wit/a.wit", SyncKind.Asset, "hash-a")
        )
      )
      val rendered = KbSync.renderLock(lock)
      val back     = KbSync.parseLock(rendered).toOption.get
      assert(back.baseCommit == "abc123")
      assert(back.get("wit/a.wit").map(_.kind).contains(SyncKind.Asset))
      // Sorted on write, so a pull that changes nothing produces no diff.
      assert(rendered.indexOf("docs/b.md") < rendered.indexOf("wit/a.wit"), "entries are written in path order")
    }
  }

  // ------------------------------------------------------------ end to end

  /** A knowledge base with one sync bundle, plus a fake upstream checkout to pull from. */
  private def syncFixture: (Path, Path, Path) < (Sync & Abort[Throwable]) =
    Path.run {
      for
        root <- scratch("sync")
        kbRoot   = root / "kb"
        upstream = root / "upstream"
        _ <- KbScaffold.newBundle(
          kbRoot,
          "vendored",
          None,
          "Vendored",
          "Mirrored upstream material.",
          KbScaffold.OkfVersion,
          today
        )
        bundleRoot = kbRoot / "bundles" / "vendored"
        _ <- KbIntentEdit.setKeys(bundleRoot / "index.md", Seq("sync" -> Some("true")))
        _ <- (bundleRoot / "sync.yaml").write(
          "upstream:\n  repo: acme/spec\n  refs_path: acme/spec\nroot: sources\n" +
            "mappings:\n  - \"docs/**\"\n  - \"schemas/**\"\ntype_map:\n  \"docs/**\": Specification Source\n"
        )
        _ <- KbSync.writeBytes(
          upstream / "docs" / "types.md",
          "---\ntitle: Types\ndescription: The types.\n---\n\n# Types\n".getBytes("UTF-8")
        )
        _ <- KbSync.writeBytes(
          upstream / "docs" / "index.md",
          "---\ntitle: Docs\ndescription: The docs.\n---\n\n# Docs\n".getBytes("UTF-8")
        )
        _ <- KbSync.writeBytes(upstream / "schemas" / "thing.yaml", "$id: thing\ntype: object\n".getBytes("UTF-8"))
      yield (kbRoot, bundleRoot, upstream)
    }

  private def loadSync(kbRoot: Path): (Kb, SyncBundle) < (Sync & Abort[Throwable]) =
    Path.run {
      for
        kb <- KbStore.load(kbRoot)
        sb <- KbSync.load(KbSync.findBundle(kb, None).get)
      yield (kb, sb.toOption.get)
    }

  "pull" - {
    "imports concepts and assets, and records both in the lock" in
      Path.run {
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb)               <- loadSync(kbRoot)
          result     <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _          <- KbSync.writeLock(sb, result.lock)
          typesText  <- (sb.localFile("docs/types.md")).read
          schemaText <- (sb.localFile("schemas/thing.yaml")).read
        yield
          assert(result.actions.count(_.verb == "added") == 3, s"got ${result.actions}")
          assert(typesText.contains("type: Specification Source"), "concepts gain a kb block")
          assert(typesText.contains("title: Types"), "upstream frontmatter is preserved")
          assert(schemaText == "$id: thing\ntype: object\n", "assets are byte-identical")
          assert(result.lock.files.count(_.kind == SyncKind.Asset) == 1, s"got ${result.lock.files}")
      }
    "writes nothing under --dry-run" in
      Path.run {
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb)               <- loadSync(kbRoot)
          result <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = true, theirs = false, prune = false)
          landed <- sb.localFile("docs/types.md").exists
        yield
          assert(result.actions.nonEmpty, "it still reports what it would do")
          assert(!landed, "dry run must not write")
      }
    "regression: a mirrored index.md is a concept, not a sub-index" in {
      // `kindOf` reserves index.md for the bundle. Inside a mirror the name is upstream's, and upstream puts
      // frontmatter in it — which used to be reported as `subindex-has-frontmatter`.
      for
        (kbRoot, _, upstream) <- syncFixture
        (_, sb)               <- loadSync(kbRoot)
        result <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
        _      <- KbSync.writeLock(sb, result.lock)
        kb     <- KbStore.load(kbRoot)
        b        = kb.bundle("vendored").get
        mirrored = b.concepts.find(_.rel.mkString("/") == "sources/docs/index.md")
      yield
        assert(mirrored.isDefined, s"got ${b.concepts.map(_.rel.mkString("/"))}")
        assert(mirrored.get.kind == DocKind.Concept, s"got ${mirrored.get.kind}")
        assert(mirrored.get.vendored, "and it is marked as vendored")
    }
    "regression: refuses a manifest path that escapes the mirror" in {
      // The same hole `add-concept` had: a relative path with `..` writes outside the bundle it claims to be in.
      assert(!KbSync.safeRelative("../escaped.md"))
      assert(!KbSync.safeRelative("/etc/passwd"))
      assert(KbSync.safeRelative("docs/spec/types.md"))
    }
  }

  /** Rewrites the fixture's manifest with a different `type_map`, which is the edit that used to have no effect. */
  private def retype(bundleRoot: Path, t: String): Unit < (Sync & Abort[Throwable]) =
    Path.run {
      (bundleRoot / "sync.yaml").write(
        "upstream:\n  repo: acme/spec\n  refs_path: acme/spec\nroot: sources\n" +
          s"mappings:\n  - \"docs/**\"\n  - \"schemas/**\"\ntype_map:\n  \"docs/**\": $t\n"
      )
    }

  "the injected block follows the manifest" - {
    "regression: a type_map edit reaches a file that is already clean" in
      Path.run {
        // The bug behind #947. `stateOf` compares projected forms, so the injected block is invisible to status and
        // pull passed over every clean file — a manifest edit was write-once, and a wrong `type` sat there forever.
        for
          (kbRoot, bundleRoot, upstream) <- syncFixture
          (_, sb0)                       <- loadSync(kbRoot)
          first    <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _        <- KbSync.writeLock(sb0, first.lock)
          _        <- retype(bundleRoot, "Design Source")
          (_, sb)  <- loadSync(kbRoot)
          rows     <- KbSync.status(sb, Some(upstream))
          again    <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          after    <- sb.localFile("docs/types.md").read
          (_, sb2) <- loadSync(kbRoot)
          settled  <- KbSync.status(sb2, Some(upstream))
        yield
          assert(
            rows.filter(_.injectionStale).map(_.path) == Seq("docs/index.md", "docs/types.md"),
            s"both concepts are stale, the asset is not: ${rows.map(r => r.path -> r.injectionStale)}"
          )
          assert(
            rows.forall(_.state == SyncState.Clean),
            s"and staleness is orthogonal to state: ${rows.map(r => r.path -> r.state.label)}"
          )
          assert(again.actions.count(_.verb == "re-injected") == 2, s"got ${again.actions}")
          assert(after.contains("type: Design Source"), s"got: $after")
          assert(after.contains("title: Types"), "upstream's frontmatter is untouched")
          assert(settled.forall(!_.injectionStale), "and a second pass has nothing left to do")
      }
    "keeps a key added inside the fence by hand" in
      Path.run {
        for
          (kbRoot, bundleRoot, upstream) <- syncFixture
          (_, sb0)                       <- loadSync(kbRoot)
          first   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _       <- KbSync.writeLock(sb0, first.lock)
          before  <- sb0.localFile("docs/types.md").read
          _       <- sb0.localFile("docs/types.md").write(before.replace("# kb:end", "reviewed_by: us\n# kb:end"))
          _       <- retype(bundleRoot, "Design Source")
          (_, sb) <- loadSync(kbRoot)
          _       <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          after   <- sb.localFile("docs/types.md").read
          rows    <- KbSync.status(sb, Some(upstream))
        yield
          assert(after.contains("reviewed_by: us"), s"the hand-added key survives: $after")
          assert(after.contains("type: Design Source"), "and the generated one is corrected")
          assert(
            rows.find(_.path == "docs/types.md").exists(_.state == SyncState.Clean),
            s"re-injection does not disturb the upstream form: ${rows.map(r => r.path -> r.state.label)}"
          )
      }
    "reports the rewrite under --dry-run without performing it" in
      Path.run {
        for
          (kbRoot, bundleRoot, upstream) <- syncFixture
          (_, sb0)                       <- loadSync(kbRoot)
          first   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _       <- KbSync.writeLock(sb0, first.lock)
          _       <- retype(bundleRoot, "Design Source")
          (_, sb) <- loadSync(kbRoot)
          dry     <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = true, theirs = false, prune = false)
          after   <- sb.localFile("docs/types.md").read
        yield
          assert(dry.actions.count(_.verb == "re-injected") == 2, s"got ${dry.actions}")
          // Its own verb, so a bulk re-injection across a mirror does not read as an import from upstream.
          assert(dry.actions.forall(a => a.verb != "added" && a.verb != "updated"), s"got ${dry.actions}")
          assert(after.contains("type: Specification Source"), "dry run must not write")
      }
    "reports a stale block through kb check, without a reference checkout" in {
      for
        (kbRoot, bundleRoot, upstream) <- syncFixture
        (_, sb0)                       <- loadSync(kbRoot)
        first    <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
        _        <- KbSync.writeLock(sb0, first.lock)
        _        <- retype(bundleRoot, "Design Source")
        (kb, sb) <- loadSync(kbRoot)
        findings <- KbSync.checkFindings(kb, sb, None)
      yield assert(
        findings.count(f => f.check == "sync-injection-stale" && f.severity == Severity.Warn) == 2,
        s"got ${findings.map(f => f.check -> f.path)}"
      )
    }
  }

  "review regressions" - {
    "regression: a binary asset survives status and push as bytes" in
      Path.run {
        // Assets were decoded as UTF-8 to hash and to export. Any invalid sequence became U+FFFD, so a freshly pulled
        // binary looked locally modified — and push then wrote the replacement characters over upstream's bytes.
        val binary = Array[Byte](0xff.toByte, 0xfe.toByte, 0x00, 0x01, 0x80.toByte, 'o', 'k')
        for
          (kbRoot, _, upstream) <- syncFixture
          _                     <- KbSync.writeBytes(upstream / "schemas" / "blob.bin", binary)
          (_, sb0)              <- loadSync(kbRoot)
          result   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _        <- KbSync.writeLock(sb0, result.lock)
          (_, sb)  <- loadSync(kbRoot)
          mirrored <- KbSync.readBytes(sb.localFile("schemas/blob.bin"))
          rows     <- KbSync.status(sb, Some(upstream))
          target   <- scratch("export-binary")
          _        <- sb.localFile("docs/types.md").read.map(t => sb.localFile("docs/types.md").write(t + "\nedit\n"))
          (_, sb2) <- loadSync(kbRoot)
          _        <- KbSync.push(sb2, target, Some(upstream), dryRun = false, includeDiverged = false)
          exportedExists <- (target / "schemas" / "blob.bin").exists
        yield
          assert(mirrored.sameElements(binary), "the mirror holds upstream's bytes verbatim")
          assert(
            rows.find(_.path == "schemas/blob.bin").map(_.state).contains(SyncState.Clean),
            s"got ${rows.find(_.path == "schemas/blob.bin").map(_.state.label)}"
          )
          assert(!exportedExists, "an unchanged asset is not rewritten")
      }
    "regression: a file deleted upstream but edited here is never pruned" in
      Path.run {
        // `deleted-upstream` was assigned before the local hash was consulted, so `pull --prune` deleted a file
        // carrying edits that were waiting to be exported — the one operation here that destroys unrecoverable work.
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb0)              <- loadSync(kbRoot)
          result     <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _          <- KbSync.writeLock(sb0, result.lock)
          before     <- sb0.localFile("docs/types.md").read
          _          <- sb0.localFile("docs/types.md").write(before + "\nWork we mean to send.\n")
          _          <- KbSync.deleteFile(upstream / "docs" / "types.md")
          (_, sb)    <- loadSync(kbRoot)
          rows       <- KbSync.status(sb, Some(upstream))
          pruned     <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = false, theirs = true, prune = true)
          stillThere <- sb.localFile("docs/types.md").exists
          content    <- sb.localFile("docs/types.md").read
        yield
          assert(
            rows.find(_.path == "docs/types.md").map(_.state).contains(SyncState.DeletedUpstreamEdited),
            s"got ${rows.find(_.path == "docs/types.md").map(_.state.label)}"
          )
          assert(stillThere, "--prune --theirs together must still not delete it")
          assert(content.contains("Work we mean to send."), "and the edit is intact")
          assert(pruned.refused.map(_.path) == Seq("docs/types.md"), s"got ${pruned.refused.map(_.path)}")
      }
    "pull populates `refused`, which is the contract the CLI's exit code rests on" in
      Path.run {
        // The library always reported refusals here; the command ignored them and exited 0, so spec-sync.py — which
        // checks only the exit code — announced "Import complete" over files it had not imported. The fix is in
        // SyncPullCmd, verified end to end rather than here; this pins the contract that fix depends on.
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb0)              <- loadSync(kbRoot)
          first <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _     <- KbSync.writeLock(sb0, first.lock)
          _     <- KbSync.writeBytes(
            upstream / "docs" / "types.md",
            "---\ntitle: Types\ndescription: Theirs.\n---\n\n# T\n".getBytes("UTF-8")
          )
          before  <- sb0.localFile("docs/types.md").read
          _       <- sb0.localFile("docs/types.md").write(before + "\nOurs.\n")
          (_, sb) <- loadSync(kbRoot)
          again   <- KbSync.pull(sb, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
        yield
          assert(again.refused.map(_.path) == Seq("docs/types.md"), s"got ${again.refused.map(_.path)}")
          assert(again.refused.head.state == SyncState.Diverged, s"got ${again.refused.head.state.label}")
      }
  }

  "status" - {
    "is clean straight after a pull, and local-only after an edit" in
      Path.run {
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb0)              <- loadSync(kbRoot)
          result   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _        <- KbSync.writeLock(sb0, result.lock)
          (_, sb)  <- loadSync(kbRoot)
          clean    <- KbSync.status(sb, Some(upstream))
          before   <- sb.localFile("docs/types.md").read
          _        <- sb.localFile("docs/types.md").write(before + "\nAn extra line.\n")
          (_, sb2) <- loadSync(kbRoot)
          edited   <- KbSync.status(sb2, Some(upstream))
        yield
          assert(clean.forall(_.state == SyncState.Clean), s"got ${clean.map(r => r.path -> r.state.label)}")
          assert(
            edited.count(_.state == SyncState.LocalOnly) == 1,
            s"got ${edited.map(r => r.path -> r.state.label)}"
          )
      }
    "reports upstream-only when upstream moves and we did not" in {
      for
        (kbRoot, _, upstream) <- syncFixture
        (_, sb0)              <- loadSync(kbRoot)
        result <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
        _      <- KbSync.writeLock(sb0, result.lock)
        _      <- KbSync.writeBytes(
          upstream / "docs" / "types.md",
          "---\ntitle: Types\ndescription: Changed.\n---\n\n# Types\n".getBytes("UTF-8")
        )
        (_, sb) <- loadSync(kbRoot)
        rows    <- KbSync.status(sb, Some(upstream))
      yield assert(
        rows.exists(r => r.path == "docs/types.md" && r.state == SyncState.UpstreamOnly),
        s"got ${rows.map(r => r.path -> r.state.label)}"
      )
    }
    "reports diverged when both sides moved" in
      Path.run {
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb0)              <- loadSync(kbRoot)
          result <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _      <- KbSync.writeLock(sb0, result.lock)
          _      <- KbSync.writeBytes(
            upstream / "docs" / "types.md",
            "---\ntitle: Types\ndescription: Theirs.\n---\n\n# Types\n".getBytes("UTF-8")
          )
          before  <- sb0.localFile("docs/types.md").read
          _       <- sb0.localFile("docs/types.md").write(before + "\nOurs.\n")
          (_, sb) <- loadSync(kbRoot)
          rows    <- KbSync.status(sb, Some(upstream))
        yield assert(
          rows.exists(r => r.path == "docs/types.md" && r.state == SyncState.Diverged),
          s"got ${rows.map(r => r.path -> r.state.label)}"
        )
      }
  }

  "push" - {
    "writes back only what changed here, and in upstream's form" in
      Path.run {
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb0)              <- loadSync(kbRoot)
          result  <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _       <- KbSync.writeLock(sb0, result.lock)
          before  <- sb0.localFile("docs/types.md").read
          _       <- sb0.localFile("docs/types.md").write(before + "\nA sentence we added.\n")
          (_, sb) <- loadSync(kbRoot)
          target  <- scratch("export")
          out     <- KbSync.push(sb, target, Some(upstream), dryRun = false, includeDiverged = false)
          (actions, refused) = out
          exported  <- (target / "docs" / "types.md").read
          untouched <- (target / "schemas" / "thing.yaml").exists
        yield
          assert(refused.isEmpty, s"got $refused")
          assert(actions.map(_.path) == Seq("docs/types.md"), s"got ${actions.map(_.path)}")
          assert(!exported.contains("kb:begin"), "the kb block must never reach upstream")
          assert(!exported.contains("kb_upstream"), "nor its keys")
          assert(
            exported == "---\ntitle: Types\ndescription: The types.\n---\n\n# Types\n\nA sentence we added.\n",
            s"got: $exported"
          )
          assert(!untouched, "unchanged files are not written")
      }
    "regression: holds back a diverged file rather than overwriting upstream's change" in
      Path.run {
        // push used to compare against the lockfile alone. A file that had moved on both sides then looked merely
        // local-only, and exporting it silently discarded upstream's edit.
        for
          (kbRoot, _, upstream) <- syncFixture
          (_, sb0)              <- loadSync(kbRoot)
          result <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
          _      <- KbSync.writeLock(sb0, result.lock)
          _      <- KbSync.writeBytes(
            upstream / "docs" / "types.md",
            "---\ntitle: Types\ndescription: Theirs.\n---\n\n# Types\n".getBytes("UTF-8")
          )
          before       <- sb0.localFile("docs/types.md").read
          _            <- sb0.localFile("docs/types.md").write(before + "\nOurs.\n")
          (_, sb)      <- loadSync(kbRoot)
          target       <- scratch("export-diverged")
          held         <- KbSync.push(sb, target, Some(upstream), dryRun = false, includeDiverged = false)
          landed       <- (target / "docs" / "types.md").exists
          forced       <- KbSync.push(sb, target, Some(upstream), dryRun = false, includeDiverged = true)
          forcedLanded <- (target / "docs" / "types.md").exists
        yield
          assert(!landed, "a diverged file must not be exported by default")
          assert(held._1.exists(_.verb == "held back"), s"and it must be reported: ${held._1}")
          assert(held._2.nonEmpty, "it counts as refused, so the command exits non-zero")
          assert(forcedLanded, "--include-diverged is the explicit override")
          assert(forced._1.exists(_.verb == "wrote"), s"got ${forced._1}")
      }
  }

  "check findings" - {
    "flags a mirrored file the lockfile expects but the mirror lacks" in {
      for
        (kbRoot, _, upstream) <- syncFixture
        (_, sb0)              <- loadSync(kbRoot)
        result   <- KbSync.pull(sb0, upstream, "deadbeef", today, dryRun = false, theirs = false, prune = false)
        _        <- KbSync.writeLock(sb0, result.lock)
        _        <- KbSync.deleteFile(sb0.localFile("docs/types.md"))
        (kb, sb) <- loadSync(kbRoot)
        findings <- KbSync.checkFindings(kb, sb, None)
      yield assert(
        findings.exists(f => f.check == "sync-lock-drift" && f.severity == Severity.Error),
        s"got ${findings.map(_.check)}"
      )
    }
  }

// ------------------------------------------------------------------------- meta

// --------------------------------------------------------------------- decisions

class KbDecisionSpec extends Test[Any]:

  private def shown(kb: Kb, text: String, bundle: Option[String] = None): Result[String, Decision] =
    KbRecords.toShow(text, KbDecision.find(kb, text, bundle), KbDecision.wording(text)).map((decision, _) => decision)

  /**
   * Writes a decision record straight to disk. Scaffolding one would go through `addConcept`, but these tests care
   * about the frontmatter the checks read, not about how it got there.
   */
  private def record(
      b: Bundle,
      name: String,
      title: String,
      state: String,
      extra: String = ""
  ): Unit < (Sync & Abort[Throwable]) =
    Path.run {
      val dir  = b.root / "decisions"
      val text =
        s"""---
           |type: Decision Record
           |title: $title
           |description: "Something was decided."
           |state: $state
           |decided: 2026-07-28
           |$extra---
           |
           |# $name
           |
           |Body.
           |""".stripMargin
      dir.mkDir.andThen((dir / s"$name.md").write(text))
    }

  "discovery" - {
    "finds records by type and reads their fields" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _  <- record(b0, "0001-first", "First", "Accepted")
        kb <- KbStore.load(kbRoot)
      yield
        val ds = KbDecision.decisions(kb)
        assert(ds.size == 1, s"got ${ds.size}")
        assert(ds.head.id == "0001", s"id was ${ds.head.id}")
        assert(ds.head.state.contains(DecisionState.Accepted))
        assert(ds.head.decided.map(_.toString).contains("2026-07-28"))
        assert(shown(kb, "1").map(_.id) == Result.succeed("0001"), "a bare `1` should find 0001")
    }

    // Ids are unique per bundle, not globally — `duplicates` only complains within one. Returning the first in sort
    // order would show an unrelated decision with nothing to say a choice had been made.
    "refuses to guess when an id means a record in more than one bundle (regression)" in {
      for
        kbRoot <- fixture(withIntent = false)
        _      <-
          KbScaffold.newBundle(kbRoot, "other", None, "Other", "A second scratch bundle.", KbScaffold.OkfVersion, today)
        kb0      <- KbStore.load(kbRoot)
        _        <- record(kb0.bundle("demo").get, "0001-here", "Here", "Accepted")
        _        <- record(kb0.bundle("other").get, "0001-there", "There", "Accepted")
        kb       <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield
        assert(
          shown(kb, "0001").failure.exists(error => error.contains("0001-here") && error.contains("0001-there")),
          "both bundles number a record 0001"
        )
        assert(shown(kb, "0001", Some("other")).map(_.slug) == Result.succeed("0001-there"), "--bundle disambiguates")
        assert(findings.forall(_.check != "decision-duplicate-id"), "same id in two bundles is legal")
    }

    // An ADR mirrored from upstream is a decision record under upstream's conventions — `ADR-0001-…` for a filename,
    // status and date in the body — so this register's schema is not its to satisfy.
    "lists a mirrored record but does not hold it to this register's schema (regression)" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _ <- (b0.root / "sync.yaml").write("repo: finos/morphir\nroot: sources\n")
          dir = b0.root / "sources" / "docs" / "adr"
          _ <- dir.mkDir
          _ <- (dir / "ADR-0001-upstream.md").write(
            "---\ntype: Decision Record\ntitle: ADR 0001\ndescription: \"Upstream's own.\"\n---\n\nBody.\n"
          )
          kb       <- KbStore.load(kbRoot)
          findings <- registerFindings(kb)
        yield
          assert(KbDecision.decisions(kb).exists(_.doc.vendored), "still discovered as a decision record")
          assert(findings.isEmpty, s"expected none, got ${findings.map(f => f.check -> f.path)}")
      }
  }

  "supersession" - {
    "requires a successor, and requires it to exist" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _  <- record(b0, "0001-orphaned", "Orphaned", "Superseded")
        _  <- record(b0, "0002-dangling", "Dangling", "Superseded", "status: deprecated\nsuperseded_by: 0099-gone.md\n")
        kb <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield
        assert(findings.exists(_.check == "decision-superseded-no-successor"), s"got ${findings.map(_.check)}")
        assert(findings.exists(_.check == "decision-superseded-unknown"), s"got ${findings.map(_.check)}")
    }

    "warns when supersession is not mutual" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        // 0002 claims to replace 0001, but 0001 still reads as current — how a chain silently breaks.
        _        <- record(b0, "0001-old", "Old", "Accepted")
        _        <- record(b0, "0002-new", "New", "Accepted", "supersedes: [\"0001\"]\n")
        kb       <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield assert(findings.exists(_.check == "decision-supersede-not-mutual"), s"got ${findings.map(_.check)}")
    }

    // The mirror of the case above. Nothing anywhere carries a `supersedes` entry, so a forward-only check has no
    // record to inspect and the one-way chain passes unreported.
    "warns when only the retired record carries the link (regression)" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _  <- record(b0, "0001-old", "Old", "Superseded", "status: deprecated\nsuperseded_by: /decisions/0002-new.md\n")
        _  <- record(b0, "0002-new", "New", "Accepted")
        kb <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield assert(findings.exists(_.check == "decision-supersede-not-mutual"), s"got ${findings.map(_.check)}")
    }

    // SnakeYAML reads an unquoted `2` as an Integer. A list accessor that kept only Strings dropped it, and every
    // supersession check downstream then behaved as if the field were absent.
    "reads an unquoted numeric `supersedes` entry (regression)" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _  <- record(b0, "0001-old", "Old", "Superseded", "status: deprecated\nsuperseded_by: /decisions/0002-new.md\n")
        _  <- record(b0, "0002-new", "New", "Accepted", "supersedes: [1]\n")
        kb <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield
        val newer = shown(kb, "0002").map(_.supersedes)
        assert(newer == Result.succeed(List("0001")), s"got $newer")
        assert(findings.isEmpty, s"expected none, got ${findings.map(_.check)}")
    }

    "resolves a path relative to the record, and a legacy id with a warning" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _        <- record(b0, "0001-old", "Old", "Superseded", "status: deprecated\nsuperseded_by: 0003-new.md\n")
        _        <- record(b0, "0002-older", "Older", "Superseded", "superseded_by: \"0003\"\n")
        _        <- record(b0, "0003-new", "New", "Accepted", "supersedes: [\"0001\", \"0002\"]\n")
        kb       <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield
        assert(findings.map(_.check).toSet == Set("superseded-by-id", "superseded-by-not-deprecated"), s"got $findings")
        assert(findings.forall(_.path.endsWith("0002-older.md")), s"got $findings")
        assert(findings.exists(_.message.contains("superseded_by: /decisions/0003-new.md")))
    }

    "is silent when both sides agree" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _  <- record(b0, "0001-old", "Old", "Superseded", "status: deprecated\nsuperseded_by: /decisions/0002-new.md\n")
        _  <- record(b0, "0002-new", "New", "Accepted", "supersedes: [\"0001\"]\n")
        kb <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield assert(findings.isEmpty, s"expected none, got ${findings.map(_.check)}")
    }
  }

  "validation" - {
    "rejects an unknown state, a duplicate id and a reasonless withdrawal" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _        <- record(b0, "0001-a", "A", "Rejected")
        _        <- record(b0, "0001-b", "B", "Accepted")
        _        <- record(b0, "0003-c", "C", "Withdrawn")
        kb       <- KbStore.load(kbRoot)
        findings <- registerFindings(kb)
      yield
        assert(findings.exists(_.check == "decision-state-unknown"), "Rejected is not a state")
        assert(findings.exists(_.check == "decision-duplicate-id"), "two records both numbered 0001")
        assert(findings.exists(_.check == "decision-withdrawn-no-reason"))
    }
  }

  "frontmatter keys" - {
    "are recognized, so they raise no unknown-key noise (regression)" in {
      for
        kbRoot <- fixture(withIntent = false)
        kb0    <- KbStore.load(kbRoot)
        b0 = kb0.bundle("demo").get
        _        <- record(b0, "0001-first", "First", "Accepted")
        kb       <- KbStore.load(kbRoot)
        findings <- KbCheck.run(kb, None, now)
      yield
        val noisy = findings.filter(f => f.check == "frontmatter-unknown-key" && f.path.contains("0001-first"))
        assert(noisy.isEmpty, s"decision keys should be recognized, got ${noisy.map(_.message)}")
    }
  }

// -------------------------------------------------------------------- the command line

/**
 * Runs the real command in a subprocess, on this suite's own classpath.
 *
 * The other suites call the functions behind the commands, and that gap once hid a `kb check` that checked nothing: its
 * program did not type as a Kyo computation, so it fell through to a by-name `run` overload and exited 0.
 */
class KbCommandSpec extends Test[Any]:

  private def kb(kbRoot: Path, args: String*): (Int, String) < Sync = KbFixtures.command(kbRoot, args*)

  "the scaffolders" - {
    "new-bundle declares OKF v0.3 without a version option" in
      Path.run {
        for
          dir         <- scratch("new-bundle")
          (exit, out) <- kb(dir / "kb", "new-bundle", "--name", "fresh", "--title", "Fresh", "--description", "New.")
          _           <- Sync.defer(assert(exit == 0, out))
          index       <- (dir / "kb" / "bundles" / "fresh" / "index.md").read
        yield assert(index.startsWith("---\nokf_version: \"0.3\"\n"), index)
      }
    "new-bundle declares the version the author names" in
      Path.run {
        for
          dir         <- scratch("new-bundle-version")
          (exit, out) <- kb(
            dir / "kb",
            "new-bundle",
            "--name",
            "old",
            "--title",
            "Old",
            "--description",
            "Old.",
            "--okf-version",
            "0.2"
          )
          _     <- Sync.defer(assert(exit == 0, out))
          index <- (dir / "kb" / "bundles" / "old" / "index.md").read
        yield assert(index.startsWith("---\nokf_version: \"0.2\"\n"), index)
      }
    "intent init declares OKF v0.3" in
      Path.run {
        for
          dir         <- scratch("intent-init")
          (exit, out) <- kb(dir / "kb", "intent", "init")
          _           <- Sync.defer(assert(exit == 0, out))
          index       <- (dir / "kb" / "bundles" / "intent" / "index.md").read
        yield assert(index.startsWith("---\nokf_version: \"0.3\"\n"), index)
      }
  }

  "check" - {
    def withConcept(staleAfter: String): Path < (Sync & Abort[Throwable]) =
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          _      <- (kbRoot / "bundles" / "demo" / "a.md").write(
            s"---\ntype: Concept\ntitle: A\ndescription: First.\nstale_after: $staleAfter\n---\n\nBody.\n"
          )
        yield kbRoot
      }

    "measures staleness at --now, to the second" in {
      for
        kbRoot      <- withConcept("\"2026-12-01T15:00:00Z\"")
        (_, before) <- kb(kbRoot, "check", "--now", "2026-12-01T14:59:59Z")
        (_, at)     <- kb(kbRoot, "check", "--now", "2026-12-01T15:00:00Z")
      yield
        assert(before.contains("0 error(s)") && !before.contains("stale-after-passed"), before)
        assert(at.contains("stale-after-passed"), at)
    }
    "measures staleness at the start of the --date day" in {
      for
        kbRoot      <- withConcept("2026-10-05")
        (exit, out) <- kb(kbRoot, "check", "--date", "2026-12-01")
      yield assert(exit == 0 && out.contains("stale-after-passed"), out)
    }
    "exits non-zero on an error (regression)" in
      Path.run {
        for
          kbRoot      <- withConcept("2030-01-01")
          _           <- (kbRoot / "bundles" / "demo" / "log.md").write("---\ntitle: Log\n---\n\n# Log\n")
          (exit, out) <- kb(kbRoot, "check")
        yield assert(exit != 0 && out.contains("log-has-frontmatter"), s"exit $exit: $out")
      }
  }

// --------------------------------------------------------------------- link resolution

class KbLinkSpec extends Test[Any]:

  "a bundle-relative link climbing above the bundle root" - {
    "is an error, even though the filesystem would collapse the `..` (regression)" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _ <- KbScaffold.addConcept(b0, "a.md", "Concept", "A", "First.", Nil, None, Nil, "Orientation", None, today)
          // `/../demo/a.md` resolves on disk — bundleRoot + "../demo/a.md" is the same file — so `link-broken` stays
          // silent while the link means something other than it says.
          _  <- (b0.root / "a.md").read.map(t => (b0.root / "a.md").write(t + "\nSee [sideways](/../demo/a.md).\n"))
          kb <- KbStore.load(kbRoot)
          findings <- KbCheck.run(kb, None, now)
        yield assert(
          findings.exists(f => f.check == "link-escapes-bundle" && f.severity == Severity.Error),
          s"got ${findings.map(_.check)}"
        )
      }
  }

  "an ordinary relative link" - {
    "resolves against the containing directory (regression)" in
      Path.run {
        for
          kbRoot <- fixture(withIntent = false)
          kb0    <- KbStore.load(kbRoot)
          b0 = kb0.bundle("demo").get
          _ <- KbScaffold.addConcept(b0, "a.md", "Concept", "A", "First.", Nil, None, Nil, "Orientation", None, today)
          _ <-
            KbScaffold.addConcept(b0, "sub/b.md", "Concept", "B", "Second.", Nil, None, Nil, "Orientation", None, today)
          // Relative links are permitted by kb/AGENTS.md, but no bundle used one — which hid a resolver bug. Folding
          // over the base path's own segments dropped the leading empty segment marking it absolute, so every relative
          // link resolved against the working directory and was reported broken.
          _  <- (b0.root / "sub" / "b.md").read.map(t => (b0.root / "sub" / "b.md").write(t + "\nSee [a](../a.md).\n"))
          kb <- KbStore.load(kbRoot)
          findings <- KbCheck.run(kb, None, now)
        yield
          val broken = findings.filter(f => f.check == "link-broken" && f.path.contains("b.md"))
          assert(broken.isEmpty, s"../a.md exists and should resolve, got ${broken.map(_.message)}")
      }
  }
