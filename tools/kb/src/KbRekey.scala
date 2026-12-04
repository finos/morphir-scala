/**
 * `kb record rekey`: gives one record a new id, with every reference to it.
 *
 * The library plans the change, writes it and compares the references and the findings again. The command adds what
 * only it knows: which record the author means, the checks of this repository, and git. Git has the old text of every
 * file, and knows the files outside `kb/bundles`, which are searched and never changed.
 */

import kyo.*
import morphir.knowledge.hosting.*
import morphir.knowledge.okf.{Register, StorePath}

object KbRekey:

  /** A decision record or an intent. */
  final case class Found(kind: String, register: Register, bundle: String, doc: Doc):

    def id: String = KbRecords.id(register, doc).fold(doc.name.stripSuffix(".md"))(_.show)

    /** Names this record only. A file name does not, because two directories can have the same one. */
    def address: String = DocRef(bundle, doc.bundlePath).render

  /** Why the record keeps its id, or that it did not get the new one completely. */
  final class Refused(message: String) extends RuntimeException(message)

  def records(kb: Kb): Chunk[Found] =
    val decisions = KbDecision.decisions(kb).map(d => Found("decision", RecordProfile.decisions, d.bundle, d.doc))
    val intents   = KbIntent.intentBundles(kb).flatMap(b =>
      KbIntent.intents(b).map(i => Found("intent", RecordProfile.intents, b.label, i.doc))
    )
    Chunk.from(decisions ++ intents)

  /** The record that an id, a file name or `bundle-label:/path.md` names. */
  def find(kb: Kb, text: String): Result[String, Found] =
    val all     = records(kb)
    val wording = KbRecords.Wording[Found](
      none = s"no decision record or intent `$text`",
      several = "records. Give one of these",
      id = _.id,
      line = _.address
    )
    DocRef.parse(text) match
      case Some(ref) => Maybe.fromOption(all.find(_.address == ref.render)).toResult(Result.fail(wording.none))
      case None      =>
        // Both registers read an id in the same way, so one search can be over the records of both.
        KbRecords.toChange(
          text,
          RecordProfile.intents.find(text, all)(r => KbRecords.names(r.register, r.doc)),
          wording
        )

  /** The id that the options ask for. */
  def newId(record: Found, prefix: Maybe[String], id: Maybe[String]): Result[String, NewId] =
    def next(area: String): Result[String, NewId] =
      KbRecords.prefix(area).map(prefix => NewId.Next(Present(prefix)))
    def exactly(text: String): Result[String, NewId] =
      record.register.readId(text).map(NewId.Exactly(_))
        .toResult(Result.fail(s"`$text` is not a record id, such as `UI-0007`"))
    if prefix.isDefined && id.isDefined then Result.fail("give --prefix or --id. Only one of the two is possible")
    else
      prefix.map(next).orElse(id.map(exactly)).getOrElse(
        Result.fail("give --prefix for the next free id, e.g. `--prefix UI`, or --id for an exact one")
      )

  /** @param outside the lines of the other tracked files, or Absent when there is no git repository to search */
  final case class Outcome(record: Found, plan: NewIdPlan, outside: Maybe[Chunk[Mention]], written: Boolean):

    /** The lines that a person should read: first those of the knowledge base. */
    def mentions(kind: MentionKind): Chunk[Mention] =
      val all = plan.mentions ++ outside.getOrElse(Chunk.empty)
      all.filter(_.kind == kind)

  def run(
      kb: Kb,
      record: Found,
      id: NewId,
      write: Boolean,
      now: java.time.Instant
  ): Outcome < (Async & Abort[Throwable]) =
    for
      (store, directory) <- KbCheck.location(kb)
      knowledge = KnowledgeStore.disk(store, directory)
      editor <- Env.run(knowledge: KnowledgeReader)(RecordEditor.live)
      key    <- KbRecords.key(record.bundle, record.doc.bundlePath)
      plan   <- editor.planNewId(
        NewIdRequest(key, id, KbCheck.mirrorsOf(kb), KbCheck.plans(kb, now))
      )
      git     <- KbGit.of(store)
      outside <- git match
        case Present(repository) => mentionsOutside(repository, directory, plan).map(Present(_))
        case Absent              => Absent: Maybe[Chunk[Mention]] < (Async & Abort[Throwable])
      // Last, so that a command that wrote the files does not fail afterwards.
      _ <- if write then commit(git, directory, knowledge, editor, plan) else (): Unit < (Async & Abort[Throwable])
    yield Outcome(record, plan, outside, write)

  // ---------------------------------------------------------------- writing

  private def commit(
      repository: Maybe[KbGit],
      directory: StorePath,
      knowledge: KnowledgeStore,
      editor: RecordEditor,
      plan: NewIdPlan
  ): Unit < (Async & Abort[Throwable]) =
    repository match
      case Absent => Abort.fail(Refused(
          s"`${directory.value}` is not in a git repository, so nothing could restore its files. Nothing is written"
        ))
      case Present(git) =>
        val base         = plan.edits.base.texts
        val (old, added) = Chunk.from(plan.edits.writes.keySet ++ plan.edits.deletes).sorted.partition(base.contains)
        val changed      = old.map(path => git.prefix + path.value)
        val restore      = git.restoring(changed, added.map(path => git.prefix + path.value))
        for
          // After the plan, because the store refuses to write when a text is not as in the plan any more.
          open    <- git.uncommitted(git.prefix + directory.value)
          tracked <- git.tracked(changed)
          _       <- refuseUncommitted(open ++ changed.filterNot(tracked.contains).filterNot(open.contains))
          _       <- Abort.run[Throwable](knowledge.commit(plan.edits)).map {
            case Result.Success(_)                                                                       => ()
            case Result.Failure(error: (HostingException.EditsOutOfDate | HostingException.EditRefused)) =>
              Abort.fail(error)
            case Result.Failure(error: HostingException.CommitFailed) if error.changed.isEmpty => Abort.fail(error)
            case Result.Failure(error) => incomplete(error, "not every file is written", restore)
            case Result.Panic(error)   => incomplete(error, "not every file is written", restore)
          }
          _ <- Abort.run[Throwable](editor.verify(plan)).map {
            case Result.Success(_)     => ()
            case Result.Failure(error) => incomplete(error, unexpected, restore)
            case Result.Panic(error)   => incomplete(error, unexpected, restore)
          }
        yield ()

  private def refuseUncommitted(files: Chunk[String]): Unit < Abort[Throwable] =
    if files.isEmpty then ()
    else
      Abort.fail(Refused(
        "commit these changes first, so that git can restore the files. Nothing is written:" +
          files.map(file => s"\n  $file").mkString
      ))

  private val unexpected = "the files are written, and they are not as in the plan"

  private def incomplete(cause: Throwable, problem: String, restore: String): Nothing < Abort[Throwable] =
    Abort.fail(
      Refused(s"$problem: ${Option(cause.getMessage).getOrElse(cause.toString)}\nrestore them with:\n  $restore")
    )

  // ---------------------------------------------------------------- the rest of the repository

  private def mentionsOutside(
      git: KbGit,
      directory: StorePath,
      plan: NewIdPlan
  ): Chunk[Mention] < (Async & Abort[Throwable]) =
    val name = plan.oldFile.value.split('/').last.stripSuffix(".md")
    val id   = plan.oldId.show
    // A file name that is only an id is not different from the id without its `.md`.
    val search = Mentions(if name == id then s"$name.md" else name, id)
    for
      files <- git.filesWith(Chunk(name, id), git.prefix + directory.value)
      found <- Kyo.foreach(files)(file => git.lines(file).map(search.in(file, _)))
    yield found.flattenChunk

  /** Finds the lines with an old file name, and those with an old id after the word `intent` or `decision`. */
  final class Mentions(fileName: String, id: String):

    // A hyphen and an underscore belong to a word, as in the mentions of the library.
    private val File = word(fileName).r.unanchored

    private val Id =
      s"(?i)(?<![\\p{L}\\p{N}])(?:intent|decision)s?(?:[-_]?|(?![\\p{L}\\p{N}]).*(?<![\\p{L}\\p{N}_-]))${
          java.util.regex.Pattern.quote(id)
        }(?![\\p{L}\\p{N}_-])".r.unanchored

    def kindOf(line: String): Maybe[MentionKind] =
      if File.matches(line) then Present(MentionKind.FileName)
      else if Id.matches(line) then Present(MentionKind.Id)
      else Absent

    def in(file: String, lines: Chunk[String]): Chunk[Mention] =
      StorePath.parse(file).toMaybe.toChunk.flatMap(path =>
        lines.zipWithIndex.flatMap((line, index) => kindOf(line).toChunk.map(Mention(path, index + 1, line, _)))
      )

    private def word(text: String): String =
      s"(?<![\\p{L}\\p{N}_-])${java.util.regex.Pattern.quote(text)}(?![\\p{L}\\p{N}_-])"

  // ---------------------------------------------------------------- rendering

  def renderText(outcome: Outcome): String =
    val plan = outcome.plan
    val sb   = StringBuilder()
    sb ++= s"${outcome.record.kind} ${plan.oldId.show} -> ${plan.newId.show}\n"
    sb ++= s"  ${plan.oldFile.value} -> ${plan.newFile.value.split('/').last}\n"
    sb ++= s"\nchanges (${plan.changes.length})\n"
    plan.changes.foreach { change =>
      sb ++= s"  ${change.file.value}:${change.line}\n"
      change.before.foreach(line => sb ++= s"    - $line\n")
      change.after.foreach(line => sb ++= s"    + $line\n")
    }
    def listed(title: String, kind: MentionKind): Unit =
      val found = outcome.mentions(kind)
      sb ++= s"\n$title (${found.length})\n"
      found.foreach(mention => sb ++= s"  ${mention.file.value}:${mention.line}\n    ${shortened(mention.text.trim)}\n")
    listed("lines that have the old file name and do not change", MentionKind.FileName)
    listed("lines that mention the old id and do not change", MentionKind.Id)
    if outcome.outside.isEmpty then
      sb ++= "\nThere is no git repository, so the files outside the knowledge base were not searched.\n"
    sb ++= (
      if outcome.written then
        "\nwritten. Every reference has the same target as before, and the checks report nothing more.\n" +
          "Read the listed lines, and run `kb refresh` to put the record in its place in the index.\n"
      else "\nnothing written. Run the command again with --write.\n"
    )
    sb.toString

  private def shortened(line: String): String = if line.length <= 160 then line else s"${line.take(160)}…"

  def renderJson(outcome: Outcome): String =
    val plan                                = outcome.plan
    def lines(of: Chunk[String]): ujson.Arr = ujson.Arr.from(of.map(ujson.Str(_)))
    ujson.write(
      ujson.Obj(
        "kind"    -> outcome.record.kind,
        "bundle"  -> outcome.record.bundle,
        "oldId"   -> plan.oldId.show,
        "newId"   -> plan.newId.show,
        "oldFile" -> plan.oldFile.value,
        "newFile" -> plan.newFile.value,
        "written" -> outcome.written,
        "changes" -> ujson.Arr.from(plan.changes.map(change =>
          ujson.Obj(
            "file"   -> change.file.value,
            "line"   -> change.line,
            "before" -> lines(change.before),
            "after"  -> lines(change.after)
          )
        )),
        "repositorySearched" -> outcome.outside.isDefined,
        "mentions"           -> ujson.Arr.from(
          (outcome.mentions(MentionKind.FileName) ++ outcome.mentions(MentionKind.Id)).map(mention =>
            ujson.Obj(
              "kind" ->
                (mention.kind match
                  case MentionKind.FileName => "file-name"
                  case MentionKind.Id       => "id"),
              "file" -> mention.file.value,
              "line" -> mention.line,
              "text" -> mention.text
            )
          )
        )
      ),
      indent = 2
    ) + "\n"
