package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.okf.{OtherPaths, StorePath}

class KnowledgeStoreTests extends Test[Any]:

  private val a: StorePath = store("kb/bundles/acme/a.md")
  private val b: StorePath = store("kb/bundles/acme/b.md")
  private val c: StorePath = store("kb/bundles/acme/c.md")

  private val files: Map[String, String] = Map(
    "kb/bundles/acme/index.md"  -> rootIndex,
    "kb/bundles/acme/a.md"      -> "old a\r\n",
    "kb/bundles/acme/b.md"      -> "old b\n",
    "kb/bundles/acme/c.md"      -> "old c\n",
    "kb/bundles/acme/image.png" -> "",
    "docs/guide.md"             -> "# Guide\n"
  )

  private def edits(
      base: StoreSnapshot,
      writes: Map[StorePath, String],
      deletes: Set[StorePath] = Set.empty
  ): StoreEdits = get(StoreEdits.of(base, writes, deletes))

  private def failure(commit: Unit < (Abort[HostingException] & Async)): Maybe[HostingException] < Async =
    Abort.run[HostingException](commit).map(_.failure)

  private def texts(snapshot: StoreSnapshot): Map[String, String] =
    snapshot.texts.map((path, text) => (path.value, text))

  private val expected: Map[String, String] = Map(
    "kb/bundles/acme/index.md" -> rootIndex,
    "kb/bundles/acme/a.md"     -> "new ä\r\n",
    "kb/bundles/acme/c.md"     -> "old c\n",
    "kb/bundles/acme/new/d.md" -> "new d\n"
  )

  /** What both stores must do, so that a host can use one in place of the other. */
  private def sameAs(store: KnowledgeStore)(using AssertScope): Unit < (Abort[HostingException] & Async) =
    for
      base <- store.snapshot
      planned = edits(base, Map(a -> "new ä\r\n", Fixtures.store("kb/bundles/acme/new/d.md") -> "new d\n"), Set(b))
      before <- store.snapshot
      _      <- store.commit(planned)
      after  <- store.snapshot
      again  <- failure(store.commit(planned))
    yield
      assert(texts(before) == texts(base))
      assert(texts(after) == expected)
      assert(texts(planned.applied) == expected)
      assert(planned.applied.assets == after.assets)
      assert(again.exists(_.getMessage.contains("acme/a.md")))

  "edits" - {
    def refused(writes: Map[StorePath, String], deletes: Set[StorePath] = Set.empty): String <
      (Abort[
        HostingException
      ] & Async) =
      memory(files).snapshot.map(base =>
        StoreEdits.of(base, writes, deletes).failure match
          case Present(HostingException.EditRefused(path, _)) => path.value
          case other                                          => other.toString
      )

    "are for visible Markdown files of the knowledge directory" in
      (for
        outside <- refused(Map(store("docs/guide.md") -> "x"))
        hidden  <- refused(Map(store("kb/bundles/.git/a.md") -> "x"))
        asset   <- refused(Map(store("kb/bundles/acme/image.png") -> "x"))
      yield assert(List(outside, hidden, asset) ==
        List("docs/guide.md", "kb/bundles/.git/a.md", "kb/bundles/acme/image.png")))
    "delete only a file that is there and is not written" in
      (for
        gone <- refused(Map.empty, Set(store("kb/bundles/gone.md")))
        both <- refused(Map(a -> "x"), Set(a))
      yield assert(List(gone, both) == List("kb/bundles/gone.md", a.value)))
    "do not have a text that is the same" in
      memory(files).snapshot.map(base => assert(edits(base, Map(a -> "old a\r\n", b -> "x")).writes == Map(b -> "x")))
    "can be checked before they are written" in {
      val linked = files ++ Map(
        "kb/bundles/acme/a.md"     -> note("A"),
        "kb/bundles/acme/b.md"     -> note("B"),
        "kb/bundles/acme/c.md"     -> note("C"),
        "kb/bundles/acme/index.md" ->
          "---\nokf_version: \"0.3\"\n---\n\n# Acme\n\n* [A](a.md) - Text.\n* [B](b.md) - Text.\n* [C](c.md) - Text.\n"
      )
      val text = note("A") + "\n[b](b.md), [guide](../../../docs/guide.md), [new](new/d.md) and [directory](new)\n"
      for
        base <- memory(linked).snapshot
        planned = edits(base, Map(a -> text, store("kb/bundles/acme/new/d.md") -> note("D")), Set(b)).applied
        result <- check(new KnowledgeReader:
          def snapshot: StoreSnapshot < (Abort[HostingException] & Async) = planned)
      yield assert(found(result, "link-broken") == List(
        "kb/bundles/acme/a.md link-broken",
        "kb/bundles/acme/index.md link-broken"
      ))
    }
  }

  "the store over memory" - {
    "reads, writes and deletes" in
      KnowledgeStore.memory(bundles, files.map((path, text) => (store(path), text))).map(sameAs)
    "does not write over a file without a text" in
      (for
        store <- KnowledgeStore.memory(bundles, Map(a -> "x"), OtherPaths(files = Set(b)))
        base  <- store.snapshot
        error <- failure(store.commit(edits(base, Map(b -> "y"))))
      yield assert(error == Present(HostingException.EditsOutOfDate(Chunk(b)))))
    "is a reader and a store in one layer" in
      Memo.run(Env.runLayer(KnowledgeStore.memoryLayer(bundles, Map(a -> "x")))(
        for
          base  <- Env.use[KnowledgeReader](_.snapshot)
          _     <- Env.use[KnowledgeStore](_.commit(edits(base, Map(a -> "y"))))
          after <- Env.use[KnowledgeReader](_.snapshot)
        yield assert(after.texts == Map(a -> "y"))
      ))
  }

  "the store over a disk" - {
    "reads, writes and deletes" in
      (for
        root <- directory(files)
        _    <- sameAs(KnowledgeStore.disk(root, bundles))
        left <- run("ls", "-A", at(root, "kb/bundles/acme").toString)
      yield assert(left.linesIterator.toList.sorted == List("a.md", "c.md", "image.png", "index.md", "new")))
    "keeps the permissions of a file" in
      (for
        root <- directory(files)
        file = at(root, a.value).toString
        _ <- run("chmod", "600", file)
        store = KnowledgeStore.disk(root, bundles)
        base  <- store.snapshot
        _     <- store.commit(edits(base, Map(a -> "new\n")))
        shown <- run("ls", "-l", file)
      yield assert(shown.startsWith("-rw-------")))
    "stops when a file cannot be written, and names those that are" in
      (for
        root <- directory(files)
        _    <- run("chmod", "400", at(root, b.value).toString)
        user <- run("id", "-u")
        store = KnowledgeStore.disk(root, bundles)
        base  <- store.snapshot
        error <- failure(store.commit(edits(base, Map(a -> "new a\n", b -> "new b\n"), Set(c))))
        after <- store.snapshot
        left  <- run("ls", "-A", at(root, "kb/bundles/acme").toString)
      yield
        // The root user can write every file.
        if user != "0" then
          val (path, changed) = error match
            case Present(HostingException.CommitFailed(path, _, changed)) => (path, changed)
            case other                                                    => throw IllegalStateException(s"got $other")
          assert(path == b)
          assert(changed == Chunk(a))
          assert(after.texts.get(a).contains("new a\n"))
          assert(after.texts.get(b).contains("old b\n"))
          assert(after.texts.contains(c))
          assert(left.linesIterator.toList.sorted == List("a.md", "b.md", "c.md", "image.png", "index.md"))
        else assert(error.isEmpty))
    "refuses edits after a file was changed, is new, or is gone" in
      (for
        root <- directory(files)
        store = KnowledgeStore.disk(root, bundles)
        base  <- store.snapshot
        _     <- Path.run(at(root, a.value).write("other\n"))
        _     <- Path.run(at(root, "kb/bundles/acme/note.md").write("[b](b.md)\n"))
        _     <- Path.run(at(root, "kb/bundles/acme/image.png").remove)
        error <- failure(store.commit(edits(base, Map(a -> "new a\n"), Set(b))))
        after <- store.snapshot
      yield
        assert(error == Present(HostingException.EditsOutOfDate(Chunk(
          a,
          Fixtures.store("kb/bundles/acme/image.png"),
          Fixtures.store("kb/bundles/acme/note.md")
        ))))
        assert(after.texts.get(a).contains("other\n"))
        assert(after.texts.contains(b)))
    "does not write over something that is not in its snapshot" in
      (for
        root <- directory(files)
        link = at(root, "kb/bundles/acme/new.md").toString
        _ <- run("ln", "-s", at(root, "gone.md").toString, link)
        store = KnowledgeStore.disk(root, bundles)
        base   <- store.snapshot
        error  <- failure(store.commit(edits(base, Map(a -> "x", Fixtures.store("kb/bundles/acme/new.md") -> "y"))))
        after  <- store.snapshot
        target <- run("readlink", link)
      yield
        assert(error == Present(HostingException.EditsOutOfDate(Chunk(Fixtures.store("kb/bundles/acme/new.md")))))
        assert(after.texts.get(a).contains("old a\r\n"))
        assert(target.endsWith("gone.md")))
    "does not write behind a symbolic link" in
      (for
        outside <- directory(Map("x.md" -> "x"))
        root    <- directory(files)
        _       <- run("ln", "-s", outside.toString, at(root, "kb/bundles/other").toString)
        store  = KnowledgeStore.disk(root, bundles)
        inside = Fixtures.store("kb/bundles/other/a.md")
        base  <- store.snapshot
        error <- failure(store.commit(edits(base, Map(a -> "x", inside -> "y"))))
        after <- store.snapshot
        left  <- run("ls", "-A", outside.toString)
      yield
        val refused = error match
          case Present(HostingException.EditRefused(path, _)) => path.value
          case other                                          => other.toString
        assert(refused == inside.value)
        assert(after.texts.get(a).contains("old a\r\n"))
        assert(left == "x.md"))
    "does not write for a snapshot of another directory" in
      (for
        root  <- directory(files)
        base  <- memory(Map("kb/bundles/a.md" -> "x")).snapshot
        error <- failure(KnowledgeStore.disk(root, store("docs")).commit(edits(base, Map(a -> "x"))))
      yield assert(error.exists(_.getMessage.contains("docs"))))
  }
