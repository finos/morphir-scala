/**
 * Domain model for an Open Knowledge Format knowledge base.
 *
 * Pure data and pure functions only — see KbStore.scala for anything that touches the filesystem. Paths are `kyo.Path`,
 * which is a value over its segments and so compares and relativizes predictably.
 */

import kyo.*
import scala.jdk.CollectionConverters.*

/**
 * Segment arithmetic over `kyo.Path`.
 *
 * `kyo.Path` is a list of segments, so containment and relativization are plain sequence operations. Call `realPath`
 * before comparing paths that may reach the same file through different symlinks.
 */
object KbPath:
  def isUnder(child: Path, base: Path): Boolean =
    child.parts.startsWith(base.parts)

  /** Segments of `child` below `base`, or None when `child` is not under `base`. */
  def segmentsUnder(child: Path, base: Path): Option[Seq[String]] =
    Option.when(isUnder(child, base))(child.parts.drop(base.parts.size).toSeq)

  /** Converts a Kyo path to the current platform's native path syntax. */
  def toNio(p: Path): java.nio.file.Path = java.nio.file.Path.of(p.toString)

  def render(p: Path): String = p.parts.filter(_.nonEmpty).mkString("/", "/", "")

/** Severity of a check finding. */
enum Severity:
  case Error, Warn, Info
  def label: String = this match
    case Error => "error"
    case Warn  => "warn"
    case Info  => "info"

/**
 * One problem found by a check. Pure data, so that any module producing findings — structural checks, provenance, the
 * intent and decision registers — can do so without depending on the check runner.
 */
case class Finding(
    severity: Severity,
    check: String,
    path: String,
    line: Option[Int],
    message: String,
    hint: Option[String] = None
):
  def location: String = line.map(l => s"$path:$l").getOrElse(path)

/**
 * The `type:` values a register claims, wherever a document carrying one sits.
 *
 * A register that discovers its records by `type:` owns that value across the whole knowledge base — `KbDecision`
 * collects every concept whose `type` is `Decision Record` no matter which bundle it is in, by design. Two things
 * follow, and both are enforced elsewhere:
 *
 *   - A mirrored document must never be *injected* with one of these. It would be pulled into the register and judged
 *     against a schema that is not its own, and nobody on this side could fix the resulting findings.
 *     `KbSync.parseManifest` rejects a `type_map` that names one.
 *   - The register that owns a value is responsible for what it does with a vendored document that carries one anyway,
 *     because upstream is free to use any string it likes.
 *
 * Exactly one value is owned today. The set is named here rather than inline so that the constraint is visible from the
 * model, and so that a second register discovering by `type:` has one place to add itself.
 */
object KbRegisters:
  /** The decision register's marker. Re-exported as `DecisionType.Name`, which is what that register reads. */
  val DecisionRecord: String = "Decision Record"

  val ownedTypes: Seq[String] = Seq(DecisionRecord)

  def owns(t: String): Boolean = ownedTypes.exists(_.equalsIgnoreCase(t.trim))

/**
 * Markdown shapes the tooling recognizes.
 *
 * An index entry is `* [Title](/path.md) - description`. Groups: (1) everything through the closing paren, so a rewrite
 * can keep the link untouched, (2) title, (3) destination, (4) trailing description, which may be absent.
 */
object KbMarkdown:
  val IndexEntry = raw"^(\s*[*-]\s+\[([^\]]*)\]\(([^)]+)\))\s*(?:-\s*(.*))?$$".r

/**
 * What role a markdown file plays inside a bundle. Only `index.md` and `log.md` are reserved by OKF; every other `.md`
 * file is a concept document.
 */
enum DocKind:
  case RootIndex, SubIndex, Log, Concept

/** A link found in a document body. */
case class LinkRef(text: String, dest: String, line: Int):
  def isExternal: Boolean   = dest.startsWith("http://") || dest.startsWith("https://") || dest.startsWith("mailto:")
  def isAnchorOnly: Boolean = dest.startsWith("#")
  def isBundleRelative: Boolean = dest.startsWith("/")

/** A provenance entry from the `sources` frontmatter family. */
case class SourceRef(id: Option[String], resource: String, title: Option[String])

/**
 * A non-markdown file mirrored into a bundle: a schema, a fixture, a sidebar descriptor.
 *
 * Assets are carried and synced but never parsed. They have no frontmatter to hold a `type`, so treating them as
 * concepts would mean every one of them failing the checks that make concepts useful.
 */
case class Asset(file: Path, bundleRoot: Path, rel: Seq[String]):
  def bundlePath: String = rel.mkString("/", "/", "").stripSuffix("/")
  def name: String       = rel.lastOption.getOrElse("")

/**
 * Parsed YAML frontmatter, kept as raw values with typed accessors over the top.
 *
 * Accessors are deliberately permissive: a missing or wrongly-typed field yields None/Nil rather than throwing, so that
 * `kb check` reports every problem in one pass instead of dying on the first.
 */
case class Frontmatter(values: Map[String, Any]):
  def has(key: String): Boolean = values.contains(key)

  def str(key: String): Option[String] = values.get(key).collect(Frontmatter.scalar)

  def strList(key: String): List[String] = values.get(key) match
    case Some(l: java.util.List[?]) => l.asScala.toList.collect(Frontmatter.scalar)
    case Some(v)                    => Frontmatter.scalar.lift(v).toList
    case None                       => Nil

  private def mapsAt(key: String): List[Map[String, Any]] = values.get(key) match
    case Some(l: java.util.List[?]) =>
      l.asScala.toList.collect { case m: java.util.Map[?, ?] => m.asScala.toMap.map((k, v) => k.toString -> v) }
    case Some(m: java.util.Map[?, ?]) =>
      List(m.asScala.toMap.map((k, v) => k.toString -> v))
    case _ => Nil

  def `type`: Option[String]      = str("type")
  def title: Option[String]       = str("title")
  def description: Option[String] = str("description")
  def resource: Option[String]    = str("resource")
  def status: Option[String]      = str("status")

  /**
   * The `stale_after` value as written. Null, an empty string and an empty list count as absent (OKF v0.3 §11.2). Any
   * other non-scalar is rendered rather than dropped, so that the check reports it as malformed: a value that cannot be
   * parsed must not read as fresh (§5.5).
   */
  def staleAfter: Option[String] = values.get("stale_after").flatMap {
    case null                              => None
    case l: java.util.List[?] if l.isEmpty => None
    case v                                 => Some(Frontmatter.scalar.applyOrElse(v, _.toString)).filter(_.nonEmpty)
  }
  def okfVersion: Option[String]   = str("okf_version")
  def supersededBy: Option[String] = str("superseded_by").map(_.trim).filter(_.nonEmpty)
  def tags: List[String]           = strList("tags")

  def sources: List[SourceRef] = mapsAt("sources").flatMap { m =>
    m.get("resource").collect { case r: String => r }.map { r =>
      SourceRef(
        id = m.get("id").collect { case s: String => s },
        resource = r,
        title = m.get("title").collect { case s: String => s }
      )
    }
  }

object Frontmatter:
  val Empty: Frontmatter = Frontmatter(Map.empty)

  /**
   * How a YAML scalar reads as a string. Shared by [[Frontmatter.str]] and [[Frontmatter.strList]] so that a value
   * means the same thing whether it stands alone or sits in a list: `supersedes: [2]` gives SnakeYAML an Integer, and a
   * list accessor that kept only Strings would drop it silently, leaving supersession unvalidated.
   */
  val scalar: PartialFunction[Any, String] = {
    case s: String            => s
    case i: Integer           => i.toString
    case l: java.lang.Long    => l.toString
    case d: java.lang.Double  => d.toString
    case b: java.lang.Boolean => b.toString
    // There is no java.util.Date case. KbStore builds SnakeYAML with no implicit timestamp tag, so an unquoted
    // `2026-07-28` arrives here as the String the author wrote. See KbStore.newYaml.
  }

  /**
   * Frontmatter keys OKF v0.3 defines: the concept keys of §4.1, §5 and §10, and the bundle metadata of §8.1. Anything
   * else is producer-specific and merely reported, never rejected.
   */
  val Known: Set[String] = Set(
    "type",
    "title",
    "description",
    "resource",
    "tags",
    "sources",
    "usage_window",
    "generated",
    "verified",
    "status",
    "superseded_by",
    "stale_after",
    "runtime",
    "parameters",
    "computation",
    "executor",
    "attester",
    "okf_version",
    "license"
  )

  /**
   * Keys this tooling defines on top of OKF, and therefore understands.
   *
   * OKF does not define them, but reporting them as unrecognized is noise rather than signal — they are the schema of
   * the intent and decision registers, validated by their own checks. Keeping them separate from [[Known]] keeps that
   * distinction honest: `Known` is what the spec says, `ProducerKnown` is what we added.
   */
  val ProducerKnown: Set[String] = Set(
    // intent register (KbIntent.scala). `superseded_by` is OKF's own key (§5.4), so it is in `Known`.
    "state",
    "kind",
    "breaking",
    "created",
    "state_since",
    "issue",
    "capability",
    "reason",
    "artifacts",
    "implementation_baselines",
    // intent bundle configuration, on the bundle-root index only
    "intent",
    "system",
    "capability_bundle",
    "stale_after_days",
    // decision register (KbDecision.scala) — `state` and `reason` are shared with intent above
    "decided",
    "supersedes",
    // Vendoring: `sync` marks a bundle that mirrors an upstream repository, `kb_upstream` records which file a
    // mirrored concept came from. Both are stripped back out by `kb sync push`.
    "sync",
    "kb_upstream"
  )

  /** OKF v0.3 §4.1 reserves the `x-` prefix for producers: no OKF version will define such a key. */
  def isExtension(key: String): Boolean = key.startsWith("x-")

  /**
   * Keys that neither OKF nor this tooling defines, and that are not extension keys, are the only ones worth reporting.
   */
  def isRecognized(key: String): Boolean = Known.contains(key) || ProducerKnown.contains(key) || isExtension(key)

  val Statuses: Set[String] = Set("draft", "stable", "deprecated")

/** A single markdown file within a bundle. `rel` holds its path segments below the bundle root. */
case class Doc(
    file: Path,
    bundleRoot: Path,
    rel: Seq[String],
    kind: DocKind,
    frontmatter: Option[Frontmatter],
    /** True when a leading `---` block was present, whether or not it parsed. */
    hasFrontmatterBlock: Boolean,
    /** Set when a frontmatter block was present but did not parse as YAML. */
    frontmatterError: Option[String],
    body: String,
    links: Seq[LinkRef],
    /** True when the file is mirrored from upstream rather than authored here. */
    vendored: Boolean = false,
    /** Lines the stripped frontmatter block occupied, so body-relative line numbers can be shifted to file ones. */
    frontmatterLines: Int = 0
):
  /** Bundle-relative path in OKF link form, e.g. `/design/annotations.md`. */
  def bundlePath: String   = rel.mkString("/", "/", "").stripSuffix("/")
  def name: String         = rel.lastOption.getOrElse("")
  def isConcept: Boolean   = kind == DocKind.Concept
  def fm: Frontmatter      = frontmatter.getOrElse(Frontmatter.Empty)
  def displayTitle: String = fm.title.getOrElse(name.stripSuffix(".md"))

/** An OKF bundle: a directory whose root `index.md` carries `okf_version`. */
case class Bundle(
    root: Path,
    name: String,
    group: Option[String],
    index: Doc,
    log: Option[Doc],
    subIndexes: Seq[Doc],
    concepts: Seq[Doc],
    assets: Seq[Asset] = Nil,
    /** Segments of the mirrored subtree, when the bundle vendors an upstream repository. */
    mirror: Option[Seq[String]] = None,
    /** `log.md` files below the bundle root. OKF permits a log at any level (§9), and each one is checked. */
    subLogs: Seq[Doc] = Nil
):
  def mirrorRoot: Option[Path] = mirror.map(_.foldLeft(root)(_ / _))
  def label: String            = group.map(g => s"$g/$name").getOrElse(name)
  def allDocs: Seq[Doc]        = Seq(index) ++ log ++ subLogs ++ subIndexes ++ concepts

  /** Concepts written here rather than mirrored — what most checks and reports mean by "the bundle's concepts". */
  def authoredConcepts: Seq[Doc]                 = concepts.filterNot(_.vendored)
  def allIndexes: Seq[Doc]                       = index +: subIndexes
  def okfVersion: Option[String]                 = index.fm.okfVersion
  def conceptAt(bundlePath: String): Option[Doc] =
    concepts.find(_.bundlePath == bundlePath)

/** A loaded knowledge base. */
case class Kb(root: Path, bundles: Seq[Bundle], strays: Seq[Path]):
  def bundle(label: String): Option[Bundle] =
    bundles.find(b => b.label == label || b.name == label)
  def concepts: Seq[(Bundle, Doc)] = bundles.flatMap(b => b.concepts.map(b -> _))
  def rel(p: Path): String         =
    KbPath.segmentsUnder(p, root).map(s => (root.parts.lastOption.toSeq ++ s).mkString("/")).getOrElse(KbPath.render(p))
