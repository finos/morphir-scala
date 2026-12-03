/**
 * Bringing derived state back in line with the markdown.
 *
 * Two kinds of derived state exist in this knowledge base:
 *
 *   - the **markdown indexes**, whose bullets mirror each concept's `description`
 *   - the **SQLite index**, which is recomputed from the files
 *
 * `refresh` reconciles both. It only makes changes that are mechanical — rewriting a bullet to match the description it
 * is supposed to mirror, or rebuilding a stale database. Adding a missing entry means choosing which section it belongs
 * under, which is a judgement call, so that is opt-in.
 */

import kyo.*

enum RefreshKind:
  case DescriptionFixed, EntryAdded, EntryMissing, IntentIndexRebuilt, IndexRebuilt, IndexFresh

case class RefreshAction(kind: RefreshKind, file: String, detail: String)

object KbRefresh:

  /**
   * Corrects the index entries that `kb check` reports: an entry whose text is not the concept's `description`, and,
   * with `addMissing`, a concept without an entry.
   *
   * The findings come from the rules of the check, so the two agree on what an entry is: a bullet that starts with a
   * link, which can be relative. A link in a sentence is not one. Only the text after the link changes, so a
   * hand-written link survives a refresh.
   */
  def refreshMarkdown(
      kb: Kb,
      addMissing: Boolean,
      section: String,
      dryRun: Boolean
  ): Seq[RefreshAction] < (Async & Abort[Throwable]) =
    for
      findings <- KbCheck.indexes(kb)
      // The index of the intent bundle is generated as a whole below.
      open =
        findings.filterNot(f => KbIntent.findBundle(kb).exists(b => b.allDocs.exists(d => kb.rel(d.file) == f.path)))
      drift = open.filter(_.check == "index-description-drift")
      fixes <- Kyo.foreach(Chunk.from(kb.bundles.flatMap(b => b.allIndexes.map(b -> _))))((b, index) =>
        fixIndex(kb, b, index, drift.filter(_.path == kb.rel(index.file)).flatMap(_.line).toSet, dryRun)
      )
      missing <- Kyo.foreach(Chunk.from(kb.bundles))(b =>
        addEntries(kb, b, open.filter(_.check == "concept-not-indexed").map(_.path).toSet, addMissing, section, dryRun)
      )
      intentIdx <- refreshIntentIndex(kb, dryRun)
    yield fixes.flattenChunk.toSeq ++ missing.flattenChunk ++ intentIdx

  /** The intent bundle's index is generated, not hand-written — that is what stops it drifting from the records. */
  private def refreshIntentIndex(kb: Kb, dryRun: Boolean): Seq[RefreshAction] < (Sync & Abort[Throwable]) =
    KbIntent.findBundle(kb) match
      case None    => (Seq.empty[RefreshAction]: Seq[RefreshAction] < (Sync & Abort[Throwable]))
      case Some(b) =>
        val action = RefreshAction(
          RefreshKind.IntentIndexRebuilt,
          kb.rel(b.index.file),
          s"${KbIntent.intents(b).size} intent grouped by state"
        )
        if dryRun then Seq(action)
        else
          KbIntentEdit.generateIndex(b, java.time.LocalDate.now()).map {
            case true  => Seq(action)
            case false => Seq.empty[RefreshAction]
          }

  /** A bullet that starts with a link: the bullet with its link, the destination, and the text after it. */
  private val Entry = raw"^(\s*[-*+]\s+\[[^\]]*\]\(<?([^)\s>]+)>?(?:\s+[^)]*)?\))(.*)$$".r

  /** @param lines where the entries with another text are, counted from 1 */
  private def fixIndex(
      kb: Kb,
      b: Bundle,
      idx: Doc,
      lines: Set[Int],
      dryRun: Boolean
  ): Chunk[RefreshAction] < (Sync & Abort[Throwable]) =
    if lines.isEmpty then (Chunk.empty[RefreshAction]: Chunk[RefreshAction] < (Sync & Abort[Throwable]))
    else
      Path.run {
        idx.file.read.map { text =>
          val all   = Chunk.from(text.replace("\r\n", "\n").linesIterator)
          val items = KbListItem.in(all.mkString("\n"))
          val fixes = Chunk.from(lines.toSeq.sorted).flatMap(number => fix(b, idx, all, items, number).toList)
          val fixed = fixes.reverse.foldLeft(all)((current, fix) =>
            current.take(fix.number - 1) ++ Chunk(fix.line) ++ current.drop(fix.number - 1 + fix.length)
          )
          val actions = fixes.map(fix =>
            RefreshAction(RefreshKind.DescriptionFixed, s"${kb.rel(idx.file)}:${fix.number}", fix.detail)
          )
          if actions.isEmpty || dryRun then actions
          else idx.file.write(fixed.mkString("\n").stripTrailing() + "\n").andThen(actions)
        }
      }

  /** The new text of an entry, which can have been on several lines. */
  private final case class Fix(number: Int, length: Int, line: String, detail: String)

  private def fix(b: Bundle, idx: Doc, lines: Chunk[String], items: Chunk[KbListItem], number: Int): Option[Fix] =
    lines.lift(number - 1).collect { case Entry(entry, destination, rest) =>
      // Only the paragraph is the text of the entry. The other blocks of its item stay.
      val end  = items.find(_.first == number).flatMap(_.paragraphEnd.toOption).getOrElse(number)
      val more = lines.slice(number, end)
      for
        target <- KbStore.resolveLink(idx, LinkRef("", destination, number))
        path = KbPath.render(target)
        wanted <- b.concepts.find(concept => KbPath.render(concept.file) == path).flatMap(_.fm.description).map(_.trim)
      yield
        val current = (rest +: more).map(_.trim).mkString(" ").trim.stripPrefix("-").trim
        Fix(
          number,
          1 + more.length,
          s"$entry - $wanted",
          s"$destination — was ${if current.isEmpty then "(no description)" else s"\"$current\""}"
        )
    }.flatten

  /** Concepts without an entry in any index. Reported always; appended only when `addMissing` is set. */
  private def addEntries(
      kb: Kb,
      b: Bundle,
      paths: Set[String],
      addMissing: Boolean,
      section: String,
      dryRun: Boolean
  ): Chunk[RefreshAction] < (Sync & Abort[Throwable]) =
    Kyo.foreach(Chunk.from(b.concepts.filter(c => paths.contains(kb.rel(c.file))))) { c =>
      if !addMissing then
        (RefreshAction(
          RefreshKind.EntryMissing,
          kb.rel(c.file),
          s"no index in ${b.label} has an entry for it — pass --add-missing to append one"
        ): RefreshAction < (Sync & Abort[Throwable]))
      else
        // Subdirectory concepts belong in that subdirectory's index when one exists.
        val idxDoc = b.subIndexes
          .find(i => c.rel.length > 1 && i.rel.dropRight(1) == c.rel.dropRight(1))
          .getOrElse(b.index)
        val action = RefreshAction(
          RefreshKind.EntryAdded,
          kb.rel(idxDoc.file),
          s"${c.bundlePath} under \"$section\""
        )
        if dryRun then (action: RefreshAction < (Sync & Abort[Throwable]))
        else
          KbScaffold
            .insertIndexEntry(idxDoc.file, section, c.displayTitle, c.bundlePath, c.fm.description.getOrElse(""))
            .andThen(action)
    }

  /** Rebuilds the SQLite index when it is missing, stale, or `force` is set. */
  def refreshDb(kb: Kb, db: Path, force: Boolean, dryRun: Boolean): Seq[RefreshAction] < (Sync & Abort[Throwable]) =
    KbIndex.status(db, kb).map {
      case Left(_) =>
        // No index yet, or one without usable metadata: build it.
        if dryRun then Seq(RefreshAction(RefreshKind.IndexRebuilt, KbPath.render(db), "absent"))
        else
          KbIndex.build(kb, db).map(s =>
            Seq(RefreshAction(RefreshKind.IndexRebuilt, KbPath.render(db), s"built ${s.docs} docs"))
          )
      case Right((builtAt, _, stale)) =>
        if stale.isEmpty && !force then
          (Seq(RefreshAction(
            RefreshKind.IndexFresh,
            KbPath.render(db),
            s"up to date (built $builtAt)"
          )): Seq[RefreshAction] < (Sync & Abort[Throwable]))
        else
          val why = if force then "forced" else s"${stale.size} file(s) changed"
          if dryRun then Seq(RefreshAction(RefreshKind.IndexRebuilt, KbPath.render(db), why))
          else
            KbIndex.build(kb, db).map(s =>
              Seq(RefreshAction(RefreshKind.IndexRebuilt, KbPath.render(db), s"rebuilt ${s.docs} docs ($why)"))
            )
    }

  // -------------------------------------------------------------- rendering

  def render(actions: Seq[RefreshAction], dryRun: Boolean, json: Boolean): String =
    if json then
      ujson.write(
        ujson.Obj(
          "dryRun"  -> dryRun,
          "changed" -> actions.count(a => a.kind != RefreshKind.IndexFresh && a.kind != RefreshKind.EntryMissing),
          "actions" -> ujson.Arr.from(actions.map { a =>
            ujson.Obj("kind" -> a.kind.toString, "file" -> a.file, "detail" -> a.detail)
          })
        ),
        indent = 2
      ) + "\n"
    else
      val sb = StringBuilder()
      actions.foreach { a =>
        val verb = a.kind match
          case RefreshKind.DescriptionFixed   => if dryRun then "would fix    " else "fixed        "
          case RefreshKind.EntryAdded         => if dryRun then "would add    " else "added        "
          case RefreshKind.EntryMissing       => "missing      "
          case RefreshKind.IntentIndexRebuilt => if dryRun then "would regen  " else "regenerated  "
          case RefreshKind.IndexRebuilt       => if dryRun then "would rebuild" else "rebuilt      "
          case RefreshKind.IndexFresh         => "fresh        "
        sb ++= s"$verb ${a.file}\n              ${a.detail}\n"
      }
      val fixed   = actions.count(_.kind == RefreshKind.DescriptionFixed)
      val added   = actions.count(_.kind == RefreshKind.EntryAdded)
      val missing = actions.count(_.kind == RefreshKind.EntryMissing)
      if actions.isEmpty then sb ++= "nothing to refresh\n"
      sb ++= s"\n$fixed description(s) ${if dryRun then "to fix" else "fixed"}"
      if added > 0 then
        sb ++= s", $added entr${if added == 1 then "y" else "ies"} ${if dryRun then "to add" else "added"}"
      if missing > 0 then sb ++= s", $missing unindexed concept(s)"
      sb ++= "\n"
      sb.toString
