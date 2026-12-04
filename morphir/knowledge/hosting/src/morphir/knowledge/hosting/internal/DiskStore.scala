package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, KnowledgeStore, StoreEdits, StoreSnapshot}
import morphir.knowledge.okf.StorePath

import java.nio.charset.StandardCharsets

private[hosting] final class DiskStore(store: Path, directory: StorePath) extends KnowledgeStore:

  private val reader = DiskReader(store, directory)

  def snapshot: StoreSnapshot < (Abort[HostingException] & Async) = reader.snapshot

  def commit(edits: StoreEdits): Unit < (Abort[HostingException] & Async) =
    for
      now   <- reader.snapshot
      _     <- Abort.get(EditedSnapshot.requireBase(edits, now))
      roots <- reader.roots
      root             = roots.directory
      texts            = edits.base.texts
      (changed, added) = Chunk.from(edits.writes.keySet).sorted.partition(texts.contains)
      deleted          = Chunk.from(edits.deletes).sorted
      _ <- Kyo.foreachDiscard(changed ++ deleted)(path => requireText(at(root, path), path, texts(path)))
      _ <- Kyo.foreachDiscard(added)(requireFree(root, _))
      _ <- run(
        added.map(path => (path, create(at(root, path), edits.writes(path)))) ++
          changed.map(path => (path, replace(at(root, path), edits.writes(path)))) ++
          deleted.map(path => (path, Path.run(at(root, path).removeExisting)))
      )
    yield ()

  private def at(root: Path, path: StorePath): Path =
    StoreFiles.below(directory, path).split('/').foldLeft(root)(_ / _)

  /** Runs each step. The error of one has the files of those before it. */
  private def run(steps: Chunk[(StorePath, DiskStore.Step)]): Unit < (Abort[HostingException] & Async) =
    Kyo.foreachDiscard(steps.zipWithIndex) { case ((path, step), index) =>
      Abort.recover[FileSystemException](error =>
        Abort.fail(HostingException.CommitFailed(path, error.getMessage, steps.take(index).map(_._1)))
      )(step)
    }

  private def create(target: Path, text: String): DiskStore.Step =
    throughTemporary(target)(_.write(text))

  /** The copy keeps the permissions of the old file. */
  private def replace(target: Path, text: String): DiskStore.Step =
    throughTemporary(target)(temporary =>
      target.copy(temporary, Path.CopyOptions(copyAttributes = true)).andThen(temporary.write(text))
    )

  /** Makes a file next to the target, and moves it over the target in one step. A reader ignores it by its name. */
  private def throughTemporary(target: Path)(make: Path => Unit < PathWrite): DiskStore.Step =
    Random.nextStringAlphanumeric(12).map { name =>
      val temporary = target.parent.getOrElse(target) / s".$name.tmp"
      val move      = Path.MoveOptions(Path.Replace.Existing, Path.Atomicity.Required)
      Sync.ensure(Path.run(temporary.remove))(Path.run(make(temporary).andThen(temporary.move(target, move))))
    }

  /**
   * The bytes of a file must be those of its text. They are not when the file is not valid UTF-8, and then a write of
   * the text would also change other characters.
   */
  private def requireText(file: Path, path: StorePath, text: String): Unit < (Abort[HostingException] & Async) =
    Disk.reading(path)(file.readBytes).map(bytes =>
      Abort.unless(bytes.is(Span.from(text.getBytes(StandardCharsets.UTF_8))))(
        HostingException.EditsOutOfDate(Chunk(path))
      )
    )

  /**
   * Nothing is at the path of a new file, and each directory on its way is a directory or is not there. The move of Kyo
   * cannot refuse a target in one step on every platform, so this is a question before the first write.
   */
  private def requireFree(root: Path, path: StorePath): Unit < (Abort[HostingException] & Async) =
    val parents = StoreFiles.parents(path).filter(parent => parent != directory && directory.encloses(parent))
    for
      _ <- Kyo.foreachDiscard(parents)(parent =>
        Disk.kindOf(at(root, parent), parent).map {
          case Disk.Kind.Directory => Kyo.unit
          case _                   => requireNothing(root, parent)(HostingException.EditRefused(
              path,
              s"`${parent.value}` is not a directory, or is a symbolic link"
            ))
        }
      )
      _ <- requireNothing(root, path)(HostingException.EditsOutOfDate(Chunk(path)))
    yield ()

  private def requireNothing(root: Path, path: StorePath)(
      error: => HostingException
  ): Unit < (Abort[HostingException] & Async) =
    Disk.reading(path)(at(root, path).exists(followLinks = false)).map(exists => Abort.when(exists)(error))

private[hosting] object DiskStore:

  type Step = Unit < (Abort[FileSystemException] & Async)
