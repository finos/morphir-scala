package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.okf.*

/** A document in another bundle, as `bundle-label:/path.md`. The label can be only the last part of a grouped one. */
private[hosting] final case class DocumentReference(bundle: String, path: String):

  /** The bundle with the complete label comes before one with only the last part of it. */
  def bundleIn(knowledge: Knowledge): Maybe[Placed] =
    knowledge.bundles.filter(_.label.value == bundle).headMaybe.orElse(
      knowledge.bundles.filter(_.label.value.split('/').last == bundle).headMaybe
    )

  /** Why the reference names no concept. */
  def problemIn(knowledge: Knowledge): Maybe[String] =
    bundleIn(knowledge) match
      case Absent =>
        Present(s"there is no bundle `$bundle`; there is ${knowledge.bundles.map(_.label.value).mkString(", ")}")
      case Present(placed) =>
        if placed.bundle.document(path).exists(_.kind == DocKind.Concept) then Absent
        else Present(s"`$bundle:$path` names no concept in ${placed.label.value}")

private[hosting] object DocumentReference:

  private val Form = "([^:\\s]+):(/\\S*)".r

  def read(text: String): Maybe[DocumentReference] =
    text.trim match
      case Form(bundle, path) => Present(DocumentReference(bundle, path))
      case _                  => Absent
