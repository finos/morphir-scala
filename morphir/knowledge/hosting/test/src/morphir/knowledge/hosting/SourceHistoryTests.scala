package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.hosting.internal.CheckoutHistory

class SourceHistoryTests extends Test[Any]:

  private val head = "0123456789abcdef0123456789abcdef01234567"

  private def url(commit: String, path: String = "/README.md"): String =
    s"https://github.com/finos/morphir/blob/$commit$path"

  private def source(resource: String): PinnedSource =
    PinnedSource.parse(resource).getOrElse(throw IllegalArgumentException(resource))

  private def knows(state: SourceState): SourceHistory = new SourceHistory:
    def find(source: PinnedSource): SourceState < (Abort[HostingException] & Async) = state

  private def check(resource: String, history: SourceHistory): List[String] < (Abort[HostingException] & Async) =
    val file = "kb/bundles/acme/orders.md" -> note("Orders", s"sources:\n  - resource: $resource")
    Fixtures.check(memory(example + file), history = history).map(shown)

  private val where = "kb/bundles/acme/orders.md:5"

  "a pinned source" - {
    "is a commit of a GitHub repository, with or without a path" in {
      val file = source(url("0123456", "/docs/my%20notes+a.md#L3"))
      assert((file.name, file.commit, file.path) == ("finos/morphir", "0123456", Present("docs/my notes+a.md")))
      assert(source(url(head, "")).path == Absent)
      assert(source(url(head, "/")).path == Absent)
      assert(source(s"https://github.com/finos/morphir/tree/$head/docs").path == Present("docs"))
    }
    "is nothing else" in {
      val others = Chunk(
        "https://github.com/finos/morphir/blob/main/README.md",
        "https://github.com/../x/blob/0123456/README.md",
        "https://github.com/finos/../blob/0123456/README.md",
        "https://github.com/a%2Fb/x/blob/0123456/README.md",
        "https://example.com/finos/morphir/blob/0123456/README.md",
        "/README.md"
      )
      assert(others.map(PinnedSource.parse).forall(_.isEmpty))
    }
  }

  "a check" - {
    "says nothing with a history that knows nothing" in
      check(url(head), SourceHistory.none).map(found => assert(found.isEmpty))
    "reports a repository without a checkout" in
      check(url(head), knows(SourceState.NoCheckout)).map(found =>
        assert(found == List(s"$where info source-ref-missing"))
      )
    "reports a checkout at another commit" in
      check(url("fffffff"), knows(SourceState.Checkout(Present(head), hasPath = true))).map(found =>
        assert(found == List(s"$where warn source-commit-drift"))
      )
    "accepts the commit, and the start of it" in
      Kyo.foreach(Chunk(head, head.take(7)))(commit =>
        check(url(commit), knows(SourceState.Checkout(Present(head), hasPath = true)))
      ).map(found => assert(found.flatten.isEmpty))
    "reports both problems of one source" in
      check(url("fffffff"), knows(SourceState.Checkout(Present(head), hasPath = false))).map(found =>
        assert(found == List(s"$where warn source-commit-drift", s"$where warn source-path-missing"))
      )
    "accepts a directory without a commit when it has the path" in
      check(url(head), knows(SourceState.Checkout(Absent, hasPath = true))).map(found => assert(found.isEmpty))
    "asks about a source one time, also when two documents have it" in {
      @volatile var asked = 0
      val counting        = new SourceHistory:
        def find(source: PinnedSource): SourceState < (Abort[HostingException] & Async) =
          asked += 1
          SourceState.NoCheckout
      val sources = s"sources:\n  - resource: ${url(head)}\n  - resource: ${url(head)}"
      val files   = example ++ Map(
        "kb/bundles/acme/orders.md" -> note("Orders", sources),
        "kb/bundles/acme/sales.md"  -> note("Sales", sources)
      )
      Fixtures.check(memory(files), history = counting).map { result =>
        assert(found(result, "source-ref").length == 2)
        assert(asked == 1)
      }
    }
  }

  "the history over checkouts" - {

    /** A directory with a checkout of `finos/morphir` that has one commit. */
    def checkouts: (Path, String) < (Async & Scope & Abort[FileSystemException | CommandException]) =
      for
        root <-
          directory(Map("finos/morphir/README.md" -> "# Morphir\n", "other/secret.md" -> "x", "a/plain/x.md" -> ""))
        repository = at(root, "finos/morphir").toString
        _ <- run("git", "init", "-q", repository)
        _ <- run("git", "-C", repository, "add", ".")
        name = Seq("-c", "user.name=Test", "-c", "user.email=test@example.com", "-c", "commit.gpgsign=false")
        _    <- run((Seq("git", "-C", repository) ++ name ++ Seq("commit", "-q", "--no-verify", "-m", "x"))*)
        head <- run("git", "-C", repository, "rev-parse", "HEAD")
      yield (root, head)

    def find(root: Path, resource: String): SourceState < (Abort[HostingException] & Async) =
      SourceHistory.checkouts(root).find(source(resource))

    "knows the commit and the files of a checkout" in
      checkouts.map((root, commit) =>
        for
          there   <- find(root, url(commit))
          gone    <- find(root, url(commit, "/gone.md"))
          nothing <- find(root, url(commit, ""))
        yield
          assert(there == SourceState.Checkout(Present(commit), hasPath = true))
          assert(gone == SourceState.Checkout(Present(commit), hasPath = false))
          assert(nothing == SourceState.Checkout(Present(commit), hasPath = true))
      )
    "knows that there is no checkout" in
      directory(Map.empty).map(root => find(root, url(head)).map(state => assert(state == SourceState.NoCheckout)))
    "does not take the commit of a repository around a directory" in
      (for
        (root, _) <- checkouts
        _         <- run("git", "init", "-q", root.toString)
        state     <- find(root, s"https://github.com/a/plain/blob/$head/x.md")
      yield assert(state == SourceState.Checkout(Absent, hasPath = true)))
    "has no commit for a repository without one" in
      (for
        root  <- directory(Map("finos/morphir/README.md" -> ""))
        _     <- run("git", "init", "-q", at(root, "finos/morphir").toString)
        state <- find(root, url(head))
      yield assert(state == SourceState.Checkout(Absent, hasPath = true)))
    "does not look outside the checkout" in
      (for
        (root, commit) <- checkouts
        _       <- run("ln", "-s", at(root, "other/secret.md").toString, at(root, "finos/morphir/link.md").toString)
        climbed <- find(root, url(commit, "/../../other/secret.md"))
        linked  <- find(root, url(commit, "/link.md"))
      yield
        assert(climbed == SourceState.Checkout(Present(commit), hasPath = false))
        assert(linked == SourceState.Checkout(Present(commit), hasPath = false)))
    "accepts a checkout that is a symbolic link" in
      (for
        (root, commit) <- checkouts
        links          <- directory(Map("finos/README.md" -> ""))
        _              <- run("ln", "-s", at(root, "finos/morphir").toString, at(links, "finos/morphir").toString)
        state          <- find(links, url(commit))
      yield assert(state == SourceState.Checkout(Present(commit), hasPath = true)))
    "fails with the name of the repository when git cannot be started" in
      checkouts.map((root, _) =>
        Abort.run[HostingException](CheckoutHistory(root, "no-such-git").find(source(url(head)))).map(result =>
          assert(result.failure == Present(
            HostingException.HistoryFailed("finos/morphir", "`no-such-git` could not be started")
          ))
        )
      )
  }
