package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.internal.Checks.{documents, info, keyLine, warning, when}
import morphir.knowledge.okf.{Bundle, DocKind, FindingSubject, Issue, PathResolution, Rule, ValidationContext}

import java.util.Locale
import scala.annotation.tailrec

/** The advisory rules about the indexes, the logs and the metadata of a bundle, and about strays. */
private[okf] object BundleRules:

  val rules: Chunk[Rule] = Chunk(
    warning("concept-not-indexed")(conceptNotIndexed),
    warning("index-description-drift")(descriptionDrift),
    warning("license-invalid")(licenseInvalid),
    info("okf-version-unknown")(versionUnknown),
    warning("log-not-newest-first")(logNotNewestFirst),
    warning("stray-markdown")(strayMarkdown)
  )

  /** An entry in any index of the bundle is enough. A bundle without an index has nothing to be missing from. */
  private def conceptNotIndexed(context: ValidationContext): Chunk[Issue] =
    context.knowledge.bundles.filter(placed => hasReadableIndexes(placed.bundle)).flatMap { placed =>
      val listed = IndexEntry.listed(placed.bundle)
      placed.bundle.concepts.map(placed.key).filterNot(key => listed.contains(key.path)).map(key =>
        Issue.at(
          key,
          "no index of the bundle links to this concept",
          hint = Present("Add an entry to the nearest `index.md`.")
        )
      )
    }

  /** The entries of an index that could not be read are unknown, so nothing can be said about the concepts in it. */
  private def hasReadableIndexes(bundle: Bundle): Boolean = (bundle.index.isDefined || bundle.subIndexes.nonEmpty) &&
    !bundle.invalid.exists(document => document.path == "index.md" || document.path.endsWith("/index.md"))

  private def descriptionDrift(context: ValidationContext): Chunk[Issue] =
    for
      placed   <- context.knowledge.bundles
      index    <- placed.bundle.index.toChunk ++ placed.bundle.subIndexes
      entry    <- IndexEntry.of(index)
      concept  <- entry.path.flatMap(placed.bundle.document).filter(_.kind == DocKind.Concept).toChunk
      expected <- concept.frontmatter.description.toChunk
      if !entry.description.map(comparable).contains(comparable(MarkdownText.plainOf(expected)))
    yield Issue.at(
      placed.key(index),
      s"the entry for ${placed.key(concept).path} does not match its description",
      entry.line,
      Present(s"Use: $expected")
    )

  /** Letter case, spacing and a full stop at the end are not drift. */
  private def comparable(description: String): String =
    MarkdownText.words(description).toLowerCase(Locale.ROOT).stripSuffix(".")

  private def licenseInvalid(context: ValidationContext): Chunk[Issue] =
    for
      placed  <- context.knowledge.bundles
      index   <- placed.bundle.index.toChunk
      license <- index.frontmatter.license.toChunk
      issue   <- when(!isSpdxExpression(license) && !isFile(placed.bundle, index.path, license))(
        Issue.at(
          placed.key(index),
          s"`license: $license` is not an SPDX expression or a file in the bundle",
          keyLine(index, "license")
        )
      )
    yield issue

  private def isFile(bundle: Bundle, from: String, path: String): Boolean =
    bundle.resolve(from, path) match
      case PathResolution.InBundle(found)                         => bundle.contains(found)
      case PathResolution.RootFallback(found)                     => bundle.contains(found)
      case PathResolution.Escapes(_) | PathResolution.External(_) => false

  private val LicenseId = "[A-Za-z0-9.+-]+".r

  /** Checks the form only. It does not know which licenses exist. */
  private def isSpdxExpression(text: String): Boolean =
    @tailrec def loop(rest: List[String], open: Int, afterLicense: Boolean): Boolean =
      rest match
        case Nil                                             => afterLicense && open == 0
        case "(" :: tail if !afterLicense                    => loop(tail, open + 1, afterLicense = false)
        case ")" :: tail if afterLicense && open > 0         => loop(tail, open - 1, afterLicense = true)
        case ("AND" | "OR" | "WITH") :: tail if afterLicense => loop(tail, open, afterLicense = false)
        case LicenseId() :: tail if !afterLicense            => loop(tail, open, afterLicense = true)
        case _                                               => false
    val tokens = text.replace("(", " ( ").replace(")", " ) ").split(' ').filter(_.nonEmpty)
    loop(tokens.toList, open = 0, afterLicense = false)

  private val KnownVersions: Set[String] = Set("0.1", "0.2", "0.3")

  private def versionUnknown(context: ValidationContext): Chunk[Issue] =
    for
      placed  <- context.knowledge.bundles
      index   <- placed.bundle.index.toChunk
      version <- index.frontmatter.okfVersion.toChunk
      issue   <- when(!KnownVersions.contains(version))(
        Issue.at(
          placed.key(index),
          s"OKF version $version is not known; read with best effort",
          keyLine(index, "okf_version")
        )
      )
    yield issue

  /** The first two sections of each log that are in the wrong order. */
  private def logNotNewestFirst(context: ValidationContext): Chunk[Issue] =
    documents(context, DocKind.Log).flatMap { (key, log) =>
      val sections = LogSection.of(log)
      val wrong    = sections.zip(sections.drop(1)).find((before, after) =>
        before.date.exists(older => after.date.exists(newer => older < newer))
      )
      Maybe.fromOption(wrong).toChunk.map((before, after) =>
        Issue.at(key, s"`${before.heading}` comes before the newer `${after.heading}`", after.line)
      )
    }

  private def strayMarkdown(context: ValidationContext): Chunk[Issue] =
    context.knowledge.strays.map(path =>
      Issue(FindingSubject.Stray(path), Absent, "the Markdown file belongs to no bundle")
    )
