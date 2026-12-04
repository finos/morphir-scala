package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.*
import morphir.knowledge.okf.*

import java.util.Locale
import scala.util.matching.Regex

private[hosting] final class NewIdPlanner(reader: KnowledgeReader) extends RecordEditor:

  import NewIdPlanner.*

  def planNewId(request: NewIdRequest): NewIdPlan < (Abort[HostingException | RecordEditException] & Async) =
    for
      base   <- reader.snapshot
      before <- References.read(base, request.mirrors)
      record <- Abort.get(recordOf(before, request))
      change <- Abort.get(changeOf(before, base, record, request.id))
      _      <- Abort.get(requireClear(before, change))
      edited = editsOf(base, before, change, request.mirrors)
      writes = edited.map((path, source, edits) => (change.files.after(path), source.edited(edits))).toMap
      edits <- Abort.get(StoreEdits.of(base, writes, Set(change.files.old)))
      after <- References.read(edits.applied, request.mirrors)
      _     <- Abort.get(requireFormerId(before, after, change))
      _     <- compare(request, base, before, edits.applied, after, change.files)
    yield NewIdPlan(
      request = request,
      oldId = change.names.oldId,
      newId = change.names.newId,
      oldFile = change.files.old,
      newFile = change.files.next,
      edits = edits,
      changes = edited.flatMap((path, source, edits) => source.changes(change.files.after(path), edits)),
      mentions = mentionsIn(edits.applied, change.names, request.mirrors)
    )

  def verify(plan: NewIdPlan): Unit < (Abort[HostingException | RecordEditException] & Async) =
    for
      next   <- reader.snapshot
      before <- References.read(plan.edits.base, plan.request.mirrors)
      after  <- References.read(next, plan.request.mirrors)
      _      <- compare(plan.request, plan.edits.base, before, next, after, Files(plan.oldFile, plan.newFile))
    yield ()

  /** Fails when a reference names something else, or when a check reports more. */
  private def compare(
      request: NewIdRequest,
      base: StoreSnapshot,
      before: References,
      next: StoreSnapshot,
      after: References,
      files: Files
  ): Unit < (Abort[HostingException | RecordEditException] & Async) =
    val changes = References.changes(before, after)(files.after)
    for
      _     <- Abort.when(changes.nonEmpty)(RecordEditException.ReferencesChanged(changes))
      now   <- Clock.now
      added <- Kyo.foreach(request.checks) { plan =>
        val instant = plan.asOf.getOrElse(now)
        for
          first  <- CheckRun.of(base, plan, SourceHistory.none, instant)
          second <- CheckRun.of(next, plan, SourceHistory.none, instant)
        yield moreFindings(first, second, files)
      }
      findings = added.flattenChunk.distinct
      _ <- Abort.when(findings.nonEmpty)(RecordEditException.FindingsAdded(findings))
    yield ()

private[hosting] object NewIdPlanner:

  /** The file of the record before and after. */
  final case class Files(old: StorePath, next: StorePath):

    def after(path: StorePath): StorePath = if path == old then next else path

  final case class Change(record: PlacedRecord, files: Files, names: Renaming)

  def recordOf(before: References, request: NewIdRequest): Result[RecordEditException, (StorePath, PlacedRecord)] =
    val path = before.knowledge.pathOf(request.record).filter(_ => before.knowledge.document(request.record).isDefined)
    path match
      case Present(file) if request.mirrors.covers(file) => Result.fail(RecordEditException.MirroredRecord(file))
      case Present(file)                                 =>
        Maybe.fromOption(before.records.get(file)) match
          case Present(record) => Result.succeed((file, record))
          case Absent          => Result.fail(RecordEditException.NotARecord(request.record))
      case Absent => Result.fail(RecordEditException.NotARecord(request.record))

  private val IdInName = "(?:[A-Z][A-Z0-9]+-)?[0-9]+".r

  def changeOf(
      before: References,
      base: StoreSnapshot,
      found: (StorePath, PlacedRecord),
      asked: NewId
  ): Result[RecordEditException, Change] =
    val (file, placed)                = found
    val PlacedRecord(records, record) = placed
    val newId                         = asked match
      case NewId.Next(prefix) => records.nextId(prefix)
      case NewId.Exactly(id)  => id
    val taken = records.records.filter(other => other.id.contains(newId) || records.formerIds(other).contains(newId))
    val unregistered = newId.prefix.filterNot(records.prefixes.contains)

    def named(oldId: RecordId): Result[RecordEditException, Change] =
      val newName = newId.show + IdInName.replaceFirstIn(record.name, "")
      val newFile = StoreFiles.child(parentOf(file), s"$newName.md")
      val newPath = record.key.path.stripSuffix(s"${record.name}.md") + s"$newName.md"
      (base.texts.keySet ++ base.assets).filter(_.value.equalsIgnoreCase(newFile.value)).minOption match
        case Some(existing) => Result.fail(RecordEditException.FileExists(newFile, existing))
        case None           =>
          Result.succeed(Change(placed, Files(file, newFile), Renaming(oldId, newId, record.name, newName, newPath)))

    record.id match
      case Absent         => Result.fail(RecordEditException.NoId(file))
      case Present(oldId) =>
        unregistered match
          case Present(prefix) =>
            val index = DocKey(records.bundle.label, "index.md")
            Result.fail(RecordEditException.PrefixNotRegistered(prefix, index, records.prefixes.meanings))
          case Absent =>
            val by = taken.flatMap(other => before.knowledge.pathOf(other.key).toChunk)
            if by.isEmpty then named(oldId) else Result.fail(RecordEditException.IdTaken(newId, by))

  private def parentOf(file: StorePath): StorePath =
    StorePath.parse(file.value.split('/').dropRight(1).mkString("/")).getOrElse(StorePath.root)

  /** No reference to the record would get a new meaning without a change of its text. */
  def requireClear(before: References, change: Change): Result[RecordEditException, Unit] =
    val old   = change.files.old
    val start = change.names.oldId.show.toLowerCase(Locale.ROOT)
    val all   = Chunk.from(before.of.toSeq.sortBy((path, _) => path)).flatMap((path, found) => found.map((path, _)))

    val ambiguous = all.collect {
      case (path, reference @ Reference(_, _, line, Named.Several(records))) if records.contains(old) =>
        RecordEditException.AmbiguousReference(path, line, reference.show, Chunk.from(records).sorted)
    }
    val headings = all.collect {
      case (path, reference)
          if (reference.named == Named.File(old) || (path == old && reference.path.isEmpty)) &&
            fragmentOf(reference).startsWith(start) =>
        RecordEditException.LinkToHeading(path, reference.line, reference.show)
    }
    (ambiguous ++ headings).headMaybe match
      case Present(error) => Result.fail(error)
      case Absent         => Result.unit

  private def fragmentOf(reference: Reference): String =
    decoded(reference.suffix.dropWhile(_ != '#').drop(1)).toLowerCase(Locale.ROOT)

  private val Escape = "%([0-7][0-9a-fA-F])".r

  /** The text with its ASCII characters decoded. An id has no others. */
  private def decoded(text: String): String =
    Escape.replaceAllIn(
      text,
      escape => Regex.quoteReplacement(Integer.parseInt(escape.group(1), 16).toChar.toString)
    )

  /** The authored documents that change, in the order of their files, with their edits. */
  def editsOf(
      base: StoreSnapshot,
      before: References,
      change: Change,
      mirrors: MirrorPolicy
  ): Chunk[(StorePath, SourceText, Chunk[TextEdit])] =
    val formerIds = change.record.records.register.formerIdsKey
    for
      (path, document) <- before.documents.filterNot((path, _) => mirrors.covers(path)).sortBy((path, _) => path)
      source = SourceText(base.texts(path))
      finder = NewIdEdits(source, document, change.names)
      named  = finder.references(before.of(path).filter(_.named == Named.File(change.files.old)))
      own    =
        if path == change.files.old then finder.heading ++ formerIds.toChunk.flatMap(finder.formerIds) else Chunk.empty
      edits = (named ++ own).distinct
      if edits.nonEmpty
    yield (path, source, edits)

  /** The new file must be a record with the new id, and with the old one as its last former id. */
  def requireFormerId(before: References, after: References, change: Change): Result[RecordEditException, Unit] =
    val PlacedRecord(records, record) = change.record
    val expected                      = records.formerIds(record) :+ change.names.oldId
    val found                         = Maybe.fromOption(after.records.get(change.files.next))
    if found.exists(next =>
        next.record.id.contains(change.names.newId) && next.records.formerIds(next.record) == expected
      )
    then Result.unit
    else Result.fail(RecordEditException.FormerIdsNotPlaced(change.files.old))

  /** The findings of each rule, severity and file that has more of them than before. */
  def moreFindings(before: CheckResult, after: CheckResult, files: Files): Chunk[(Maybe[StorePath], Finding)] =
    def grouped(result: CheckResult, rename: StorePath => StorePath): Map[Kind, Chunk[(Maybe[StorePath], Finding)]] =
      result.report.findings.map(finding => (CheckRun.fileOf(result.knowledge, finding).map(rename), finding))
        .groupBy((file, finding) => (finding.rule, finding.severity, file))

    val old = grouped(before, files.after)
    Chunk.from(grouped(after, identity)).filter((kind, found) => found.length > old.get(kind).fold(0)(_.length))
      .flatMap((_, found) => found).sortBy((_, finding) => finding)

  private type Kind = (RuleName, Severity, Maybe[StorePath])

  /** The lines of the authored files that still have the old name or the old id. */
  def mentionsIn(next: StoreSnapshot, names: Renaming, mirrors: MirrorPolicy): Chunk[Mention] =
    val fileName = if names.oldName == names.oldId.show then s"${names.oldName}.md" else names.oldName
    for
      (path, text)  <- Chunk.from(next.texts).filterNot((path, _) => mirrors.covers(path)).sortBy((path, _) => path)
      (line, index) <- SourceText(text).lines.zipWithIndex
      if !line.startsWith("former_ids:")
      kind <-
        if SourceText.wordsIn(line, fileName).nonEmpty then Chunk(MentionKind.FileName)
        else if SourceText.wordsIn(line, names.oldId.show).nonEmpty then Chunk(MentionKind.Id)
        else Chunk.empty
    yield Mention(path, index + 1, line, kind)
