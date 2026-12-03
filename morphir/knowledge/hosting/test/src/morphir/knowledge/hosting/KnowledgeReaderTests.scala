package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.okf.{OtherPaths, StorePath}

class KnowledgeReaderTests extends Test[Any]:

  private def texts(snapshot: StoreSnapshot): List[String] = snapshot.texts.keys.map(_.value).toList.sorted

  private def existing(reader: KnowledgeReader, paths: String*): OtherPaths < (Abort[HostingException] & Async) =
    reader.snapshot.map(_.existing(paths.map(store).toSet))

  private def failure(reader: KnowledgeReader): Maybe[HostingException] < Async =
    Abort.run[HostingException](reader.snapshot).map(_.failure)

  private val more: Map[String, String] = example ++ Map(
    "kb/bundles/acme/image.png"       -> "",
    "kb/bundles/acme/.hidden/note.md" -> "# Hidden\n",
    "kb/bundles/acme/.note.md"        -> "# Hidden\n"
  )

  /** What both readers must do, so that a host can use one in place of the other. */
  private def sameAs(reader: KnowledgeReader)(using AssertScope): Unit < (Abort[HostingException] & Async) =
    for
      snapshot <- reader.snapshot
      others   <- snapshot.existing(
        Set("docs/guide.md", "docs", "docs/gone.md", "docs/guide.md/x", "kb/bundles/acme/.note.md").map(store)
      )
    yield
      assert(snapshot.directory == bundles)
      assert(texts(snapshot) == List("kb/bundles/acme/index.md", "kb/bundles/acme/orders.md"))
      assert(snapshot.texts.get(store("kb/bundles/acme/index.md")).contains(rootIndex))
      assert(snapshot.assets == Set(store("kb/bundles/acme/image.png")))
      assert(others.files == Set("docs/guide.md", "kb/bundles/acme/.note.md").map(store))
      assert(others.directories == Set(store("docs")))

  "the reader over memory" - {
    "gives the files below the directory, and answers about the others" in sameAs(memory(more))
    "knows directories without a file" in
      existing(memory(example, OtherPaths(directories = Set(store("docs/empty")))), "docs/empty").map(others =>
        assert(others.directories == Set(store("docs/empty")))
      )
    "fails without the directory" in
      failure(memory(Map("docs/guide.md" -> ""))).map(error =>
        assert(error == Present(HostingException.DirectoryNotFound(bundles)))
      )
    "can have the whole store as its directory" in
      KnowledgeReader.memory(StorePath.root, Map(store("a.md") -> "")).snapshot.map(snapshot =>
        assert(texts(snapshot) == List("a.md"))
      )
  }

  "the reader over a disk" - {
    "gives the files below the directory, and answers about the others" in
      directory(more).map(root => sameAs(KnowledgeReader.disk(root, bundles)))
    "fails without the directory" in
      directory(Map("docs/guide.md" -> "")).map(root =>
        failure(KnowledgeReader.disk(root, bundles)).map { error =>
          assert(error == Present(HostingException.DirectoryNotFound(bundles)))
          assert(error.exists(_.getMessage.contains("kb/bundles")))
        }
      )
    "fails without the store" in
      directory(Map.empty).map(root =>
        failure(KnowledgeReader.disk(root / "gone", bundles)).map(error => assert(error.isDefined))
      )
    "does not read a file or a directory behind a symbolic link" in
      (for
        outside <- directory(Map("secret.md" -> "# Secret\n", "other/index.md" -> rootIndex))
        root    <- directory(example)
        _       <- run("ln", "-s", (outside / "secret.md").toString, at(root, "kb/bundles/acme/secret.md").toString)
        _       <- run("ln", "-s", (outside / "other").toString, at(root, "kb/bundles/other").toString)
        _       <- run("ln", "-s", at(root, "docs/guide.md").toString, at(root, "kb/bundles/acme/guide.md").toString)
        reader = KnowledgeReader.disk(root, bundles)
        snapshot <- reader.snapshot
        others   <- snapshot.existing(
          Set("acme/secret.md", "other", "other/index.md", "acme/guide.md").map(path => store(s"kb/bundles/$path"))
        )
      yield
        assert(texts(snapshot) == List("kb/bundles/acme/index.md", "kb/bundles/acme/orders.md"))
        assert(snapshot.assets.isEmpty)
        // Only the link whose target is inside the store is something that a document can link to.
        assert(others == OtherPaths(files = Set(store("kb/bundles/acme/guide.md")))))
    "reads a store that is behind a symbolic link" in
      (for
        root   <- directory(example)
        parent <- directory(Map.empty)
        link = parent / "link"
        _        <- run("ln", "-s", root.toString, link.toString)
        snapshot <- KnowledgeReader.disk(link, bundles).snapshot
        others   <- snapshot.existing(Set(store("docs/guide.md")))
      yield
        assert(texts(snapshot).length == 2)
        assert(others.files.size == 1))
    "fails when the directory leads out of the store" in
      (for
        outside <- directory(Map("acme/index.md" -> rootIndex))
        root    <- directory(Map("kb/README.md" -> ""))
        _       <- run("ln", "-s", outside.toString, at(root, "kb/bundles").toString)
        error   <- failure(KnowledgeReader.disk(root, bundles))
      yield assert(error == Present(HostingException.DirectoryOutsideStore(bundles))))
    "fails with the path of a file that cannot be read" in
      (for
        root <- directory(example)
        file = at(root, "kb/bundles/acme/orders.md").toString
        _     <- run("chmod", "000", file)
        user  <- run("id", "-u")
        error <- failure(KnowledgeReader.disk(root, bundles))
      yield
        // The root user can read every file.
        if user != "0" then
          val path = error match
            case Present(HostingException.ReadFailed(path, _)) => path.value
            case other                                         => other.toString
          assert(path == "kb/bundles/acme/orders.md")
        else assert(error.isEmpty))
  }
