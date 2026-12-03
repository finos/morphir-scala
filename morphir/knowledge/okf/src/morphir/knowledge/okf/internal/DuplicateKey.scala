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

  /** The duplicates of a document. A value that aliases repeat counts one time, where it is written. */
  def of(document: Concept): Chunk[DuplicateKey] =
    document.frontmatterText.map(text => Yaml.parse(text.unwrap)) match
      case Present(Result.Success(root @ Yaml.Node.Mapping(entries, _))) =>
        val keys = Keys(scalarAnchors(root).toMap)
        keys.repeated(entries).map(DuplicateKey(_, Absent)) ++
          entries.flatMap((key, value) => keys.below(value).map(DuplicateKey(_, Present(keys.nameOf(key)))))
      case _ => Chunk.empty

  /** @param anchors the texts that an alias can stand for, because a key can be an alias too */
  private final class Keys(anchors: Map[String, String]):

    def below(node: Yaml.Node): Chunk[String] =
      node match
        case Yaml.Node.Mapping(entries, _) => repeated(entries) ++ entries.flatMap((_, value) => below(value))
        case Yaml.Node.Sequence(items, _)  => items.flatMap(below)
        case _                             => Chunk.empty

    def repeated(entries: Chunk[(Yaml.Node, Yaml.Node)]): Chunk[String] =
      val names = entries.map((key, _) => nameOf(key))
      Chunk.from(names.diff(names.distinct).distinct)

    def nameOf(key: Yaml.Node): String =
      key match
        case Yaml.Node.Scalar(text, _) => text
        case Yaml.Node.Alias(name, _)  => anchors.getOrElse(name.value, s"*${name.value}")
        case other                     => other.toString

  private def scalarAnchors(node: Yaml.Node): Chunk[(String, String)] =
    node match
      case Yaml.Node.Scalar(text, meta)  => meta.anchor.toChunk.map(anchor => (anchor.value, text))
      case Yaml.Node.Sequence(items, _)  => items.flatMap(scalarAnchors)
      case Yaml.Node.Mapping(entries, _) =>
        entries.flatMap((key, value) => scalarAnchors(key) ++ scalarAnchors(value))
      case Yaml.Node.Alias(_, _) => Chunk.empty
