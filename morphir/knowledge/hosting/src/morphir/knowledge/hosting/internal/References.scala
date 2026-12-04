package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.internal.RecordRules.textOf
import morphir.knowledge.hosting.{
  HostingException, MirrorPolicy, RecordProfile, RecordType, ReferenceChange, StoreSnapshot
}
import morphir.knowledge.okf.*
import morphir.langkit.markdown.MdNode

/** What a reference names. A file is a file or a directory of the store, whether its document can be read or not. */
private[hosting] enum Named derives CanEqual:
  case File(path: StorePath)

  /** Records that share the id or the file name. */
  case Several(paths: Set[StorePath])

  /** A path of the store, an id or another text, where nothing is. */
  case Missing(text: String)

  /** A URI, or a heading of the same document. */
  case Elsewhere(text: String)

  def files: Set[StorePath] =
    this match
      case File(path)                => Set(path)
      case Several(paths)            => paths
      case Missing(_) | Elsewhere(_) => Set.empty

  def map(rename: StorePath => StorePath): Named =
    this match
      case File(path)     => File(rename(path))
      case Several(paths) => Several(paths.map(rename))
      case other          => other

  def show: String =
    this match
      case File(path)      => path.value
      case Several(paths)  => paths.toSeq.sorted.map(_.value).mkString(" or ")
      case Missing(text)   => s"nothing at `$text`"
      case Elsewhere(text) => text

/** How the text of a [[Reference]] names its target. */
private[hosting] enum Written derives CanEqual:

  /** The destination of this link. */
  case InLink(node: MdNode.Link)

  /** A path, in a frontmatter key. */
  case ByPath(field: String)

  /** A complete record id, in a frontmatter key. */
  case ById(field: String)

  /** A file name without `.md`, in a frontmatter key. */
  case ByName(field: String)

  def key: Maybe[String] =
    this match
      case InLink(_)   => Absent
      case ByPath(key) => Present(key)
      case ById(key)   => Present(key)
      case ByName(key) => Present(key)

private[hosting] final case class Reference(text: String, form: Written, line: Maybe[Int], named: Named)
    derives CanEqual:

  /** The fragment and the query of a path. */
  def suffix: String = text.drop(pathLength)

  /** The text in front of the suffix. */
  def path: String = text.take(pathLength)

  private def pathLength: Int =
    form match
      case Written.InLink(_) | Written.ByPath(_) => text.takeWhile(char => char != '#' && char != '?').length
      case Written.ById(_) | Written.ByName(_)   => text.length

  def show: String = form.key.fold(s"the link to `$text`")(key => s"`$key: $text`")

/** A record with the bundle that it is in. */
private[hosting] final case class PlacedRecord(records: BundleRecords, record: RegisterRecord)

/**
 * Every reference of a knowledge base: the links of all documents, the path fields, and the fields that name a record.
 *
 * The rules do not report all of them. OKF gives no edge to a path field without a target, and no rule reads the
 * `capability` of an intent before its release.
 */
private[hosting] final class References(
    val knowledge: Knowledge,
    val documents: Chunk[(StorePath, Concept)],
    val records: Map[StorePath, PlacedRecord],
    val of: Map[StorePath, Chunk[Reference]]
)

private[hosting] object References:

  def read(snapshot: StoreSnapshot, mirrors: MirrorPolicy): References < (Abort[HostingException] & Async) =
    KnowledgeLoader.load(snapshot, Chunk.empty, mirrors).map { knowledge =>
      val documents = knowledge.documents.flatMap((placed, document) =>
        knowledge.pathOf(placed.key(document)).toChunk.map(path => (path, placed, document))
      )
      val records = recordsOf(knowledge, mirrors)
      val graph   = Graph.build(knowledge)
      val files   = snapshot.texts.keySet ++ snapshot.assets
      new References(
        knowledge,
        documents.map((path, _, document) => (path, document)),
        records,
        documents.map { (path, placed, document) =>
          val record = Maybe.fromOption(records.get(path))
          val all    =
            links(knowledge, graph, placed, document) ++
              pathFields(files, placed, document, record) ++
              record.toChunk.flatMap(recordFields(knowledge, files, _))
          (path, all)
        }.toMap
      )
    }

  /**
   * The references that name something else after a change, where `renamed` gives the file that a file of the first set
   * is in the second one. A reference that is gone names nothing.
   */
  def changes(before: References, after: References)(renamed: StorePath => StorePath): Chunk[ReferenceChange] =
    val back = before.of.keys.map(path => (renamed(path), path)).toMap
    Chunk.from((before.of.keySet.map(renamed) ++ after.of.keySet).toSeq.sorted).flatMap { path =>
      val old    = Maybe.fromOption(back.get(path))
      val first  = old.map(before.of).getOrElse(Chunk.empty)
      val second = after.of.getOrElse(path, Chunk.empty)
      first.map(Present(_)).zipAll(second.map(Present(_)), Absent, Absent).collect {
        case (one, two) if one.map(meaning(renamed)) != two.map(meaning(identity)) =>
          val shown = one.orElse(two)
          ReferenceChange(
            document = old.getOrElse(path),
            line = shown.flatMap(_.line),
            reference = shown.fold("")(_.show),
            before = one.fold("no reference")(_.named.show),
            after = two.fold("no reference")(_.named.show)
          )
      }
    }

  private def meaning(rename: StorePath => StorePath)(reference: Reference): (Maybe[String], Named, String) =
    (reference.form.key, reference.named.map(rename), reference.suffix)

  private def recordsOf(knowledge: Knowledge, mirrors: MirrorPolicy): Map[StorePath, PlacedRecord] =
    val all =
      for
        placed <- knowledge.bundles
        kind   <- Chunk.from(RecordType.values)
        records = RecordProfile.register(kind)
          .in(placed, concept => !knowledge.pathOf(placed.key(concept)).exists(mirrors.covers))
        record <- records.records
        path   <- knowledge.pathOf(record.key).toChunk
      yield (path, PlacedRecord(records, record))
    all.toMap

  private def links(knowledge: Knowledge, graph: Graph, placed: Placed, document: Concept): Chunk[Reference] =
    val edges = graph.outbound(placed.key(document)).filter(_.kind == EdgeKind.BodyLink)
    val nodes = MarkdownNodes.links(document.body)
    // Both are the links of the body in document order.
    edges.zip(nodes).map((edge, node) =>
      Reference(edge.link.destination, Written.InLink(node), edge.line, named(knowledge, edge.target))
    )

  private def named(knowledge: Knowledge, target: Target): Named =
    target match
      case Target.Document(key)    => knowledge.pathOf(key).fold(Named.Missing(key.show))(Named.File(_))
      case Target.Asset(path)      => Named.File(path)
      case Target.Directory(path)  => Named.File(path)
      case Target.Missing(path)    => Named.Missing(path.fold("")(_.value))
      case Target.External(uri)    => Named.Elsewhere(uri)
      case Target.Anchor(fragment) => Named.Elsewhere(s"#$fragment")

  private def pathFields(
      files: Set[StorePath],
      placed: Placed,
      document: Concept,
      record: Maybe[PlacedRecord]
  ): Chunk[Reference] =
    val fields       = document.frontmatter
    val supersededBy = fields.supersededBy.filterNot(_ =>
      record.exists(found => found.records.successor(found.record).exists(_.form == ReferenceForm.ById))
    )
    val written = fields.resource.toChunk.map(("resource", _)) ++
      fields.sources.map(source => ("sources", source.resource)) ++
      supersededBy.toChunk.map(("superseded_by", _))
    written.map((key, text) =>
      Reference(text, Written.ByPath(key), document.lineOfKey(key), atPath(files, placed, document, text))
    )

  private def atPath(files: Set[StorePath], placed: Placed, document: Concept, text: String): Named =
    placed.bundle.resolve(document.path, text) match
      case PathResolution.External(uri) => Named.Elsewhere(uri)
      case other                        => StorePath.parse(s"${placed.root.value}/${other.target}").toMaybe match
          case Present(path) if files.contains(path) => Named.File(path)
          case _                                     => Named.Missing(other.target)

  private def recordFields(knowledge: Knowledge, files: Set[StorePath], placed: PlacedRecord): Chunk[Reference] =
    val PlacedRecord(records, record) = placed

    def reference(key: String, found: RecordReference): Reference =
      val form = found.form match
        case ReferenceForm.ById   => Written.ById(key)
        case ReferenceForm.ByName => Written.ByName(key)
        case ReferenceForm.ByPath => Written.ByPath(key)
      val paths = found.target.records.flatMap(target => knowledge.pathOf(target.key).toChunk)
      val named = paths.toList match
        case Nil        => Named.Missing(found.written)
        case one :: Nil => Named.File(one)
        case _          => Named.Several(paths.toSet)
      Reference(found.written, form, record.document.lineOfKey(key), named)

    val successor    = records.successor(record).filter(_.form == ReferenceForm.ById).map(reference("superseded_by", _))
    val predecessors = records.register.supersedesKey.toChunk
      .flatMap(key => records.predecessors(record).map(reference(key.value, _)))
    val capability =
      if records.register.name != RecordProfile.intents.name then Absent
      else
        record.document.textOf("capability").map(_.trim).map(text =>
          val named =
            for
              read   <- DocumentReference.read(text)
              bundle <- read.bundleIn(knowledge)
              path   <- StorePath.parse(s"${bundle.root.value}/${read.path}").toMaybe
              if files.contains(path)
            yield Named.File(path)
          Reference(
            text,
            Written.ByPath("capability"),
            record.document.lineOfKey("capability"),
            named.getOrElse(Named.Missing(text))
          )
        )
    successor.toChunk ++ predecessors ++ capability.toChunk
