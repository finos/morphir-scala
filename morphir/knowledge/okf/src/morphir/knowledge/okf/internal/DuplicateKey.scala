package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.Concept

/**
 * A key that one frontmatter mapping has more than one time.
 *
 * @param in
 *   the top-level key whose value has the mapping. It is absent when the key is a top-level key itself.
 */
private[okf] final case class DuplicateKey(key: String, in: Maybe[String]) derives CanEqual

private[okf] object DuplicateKey:

  /** The duplicates of a document, each one time for its mapping. This reads no alias, so a mapping counts one time. */
  def of(document: Concept): Chunk[DuplicateKey] =
    document.frontmatterText.map(text => Yaml.parse(text.unwrap)) match
      case Present(Result.Success(Yaml.Node.Mapping(entries, _))) =>
        repeated(entries).map(DuplicateKey(_, Absent)) ++
          entries.flatMap((key, value) => below(value).map(DuplicateKey(_, Present(nameOf(key)))))
      case _ => Chunk.empty

  private def below(node: Yaml.Node): Chunk[String] =
    node match
      case Yaml.Node.Mapping(entries, _) => repeated(entries) ++ entries.flatMap((_, value) => below(value))
      case Yaml.Node.Sequence(items, _)  => items.flatMap(below)
      case Yaml.Node.Scalar(_, _)        => Chunk.empty
      case Yaml.Node.Alias(_, _)         => Chunk.empty

  private def repeated(entries: Chunk[(Yaml.Node, Yaml.Node)]): Chunk[String] =
    val names = entries.map((key, _) => nameOf(key))
    Chunk.from(names.diff(names.distinct).distinct)

  /** Kyo's parser gives only scalar keys. It does not resolve an alias there: `*k` is the text of that key. */
  private def nameOf(key: Yaml.Node): String =
    key match
      case Yaml.Node.Scalar(text, _) => text
      case other                     => other.toString
