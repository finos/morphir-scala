package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, MirrorPolicy, StoreSnapshot}
import morphir.knowledge.okf.*

/** Makes the documents that the rules see from the files that a reader gives. */
private[hosting] object KnowledgeLoader:

  /** The bundles and the strays of a snapshot, with the targets outside them that the links of the documents have. */
  def load(
      snapshot: StoreSnapshot,
      profiles: Chunk[Profile],
      mirrors: MirrorPolicy
  ): Knowledge < (Abort[HostingException] & Async) =
    Abort.get(place(snapshot, profiles, mirrors).mapFailure(HostingException.InvalidKnowledge(_))).map { knowledge =>
      val asked = Graph.build(knowledge, profiles).broken.flatMap(_.target match
        case Target.Missing(path) => path.toChunk
        case _                    => Chunk.empty).toSet
      if asked.isEmpty then knowledge else snapshot.existing(asked).map(knowledge.withOthers)
    }

  private def place(
      snapshot: StoreSnapshot,
      profiles: Chunk[Profile],
      mirrors: MirrorPolicy
  ): Result[OkfError, Knowledge] =
    val roots  = bundleRoots(snapshot.texts)
    val strays = Chunk.from(snapshot.texts.keys).sorted
      .filterNot(path => roots.exists(_.encloses(path)) || StoreFiles.segments(path).lastMaybe.contains("README.md"))

    def placed(root: StorePath): Result[OkfError, Placed] =
      val texts =
        snapshot.texts.collect { case (path, text) if root.encloses(path) => (StoreFiles.below(root, path), text) }
      val assets = snapshot.assets.filter(root.encloses).map(StoreFiles.below(root, _))
      for
        label  <- BundleLabel.parse(labelOf(snapshot.directory, root))
        bundle <- Bundle.load(label.value, texts, assets, profiles)
      yield Placed(label, root, withoutReservedNames(bundle, path => mirrors.covers(StoreFiles.child(root, path))))

    Result.collect(roots.map(placed)).flatMap(bundles => Knowledge(Chunk.from(bundles), strays))

  /**
   * The directories whose `index.md` says that they are a bundle. There is none inside another one.
   *
   * OKF does not need an index in a bundle. Without one, a host cannot see where a bundle starts.
   */
  private def bundleRoots(texts: Map[StorePath, String]): Chunk[StorePath] =
    val declared = texts.collect {
      case (path, text) if StoreFiles.segments(path).lastMaybe.contains("index.md") && declaresBundle(text) =>
        StorePath.parse(path.value.stripSuffix("index.md")).getOrElse(StorePath.root)
    }
    // A path sorts after the directories above it.
    Chunk.from(declared).sorted.foldLeft(Chunk.empty[StorePath])((roots, next) =>
      if roots.exists(_.encloses(next)) then roots else roots :+ next
    )

  private def declaresBundle(index: String): Boolean =
    Concept.parse("index.md", index) match
      // The key is enough. A version without a valid value is a problem of the bundle, and not a reason to ignore it.
      case Result.Success(document) =>
        document.frontmatter.okfVersion.isDefined || document.lineOfKey("okf_version").isDefined
      // Without this, one error in the YAML of an index would make a stray of every file of its bundle.
      case _ => index.linesIterator.exists(_.startsWith("okf_version:"))

  private def labelOf(directory: StorePath, root: StorePath): String =
    val below = StoreFiles.below(directory, root)
    if below.nonEmpty then below else StoreFiles.segments(root).lastMaybe.getOrElse("knowledge")

  /** OKF reserves `index.md` and `log.md` for the bundle, and a mirrored tree is not a part of it in that sense. */
  private def withoutReservedNames(bundle: Bundle, isMirrored: String => Boolean): Bundle =
    val (indexes, subIndexes) = bundle.subIndexes.partition(document => isMirrored(document.path))
    val (mirroredLogs, logs)  = bundle.logs.partition(document => isMirrored(document.path))
    val (typed, untyped)      = (indexes ++ mirroredLogs).partition(_.frontmatter.`type`.exists(_.nonEmpty))
    if indexes.isEmpty && mirroredLogs.isEmpty then bundle
    else
      bundle.copy(
        subIndexes = subIndexes,
        logs = logs,
        concepts = inOrder(bundle.concepts ++ typed.map(_.copy(kind = DocKind.Concept))),
        skipped = inOrder(bundle.skipped ++ untyped.map(_.copy(kind = DocKind.Skipped)))
      )

  private def inOrder(documents: Chunk[Concept]): Chunk[Concept] = Chunk.from(documents.sortBy(_.path))
