/**
 * Loading and parsing: filesystem to [[Kb]].
 *
 * Frontmatter is parsed with SnakeYAML (full YAML, so nested `sources` entries survive), and the body with
 * commonmark-java (so links come from a real parser rather than a regex that would trip over code fences). File access
 * goes through `kyo.Path`, so everything below the pure-parsing layer is a `Sync` effect.
 */

import kyo.*
import scala.jdk.CollectionConverters.*
import org.commonmark.ext.footnotes.FootnotesExtension
import org.commonmark.node.{AbstractVisitor, Link, Node, Text}
import org.commonmark.parser.{IncludeSourceSpans, Parser}
import org.yaml.snakeyaml.{DumperOptions, LoaderOptions, Yaml}
import org.yaml.snakeyaml.constructor.SafeConstructor
import org.yaml.snakeyaml.nodes.Tag
import org.yaml.snakeyaml.representer.Representer
import org.yaml.snakeyaml.resolver.Resolver

object KbStore:

  /**
   * Footnotes are part of the OKF v0.3 body dialect (§4.2), and a citation is one (§5.1). Without the extension,
   * `[^spec]: SPEC` is a link reference definition, and each `[^spec]` reads as a link to a file named SPEC.
   */
  private val parser: Parser =
    Parser
      .builder()
      .extensions(java.util.List.of(FootnotesExtension.create()))
      .includeSourceSpans(IncludeSourceSpans.BLOCKS_AND_INLINES)
      .build()

  /**
   * SnakeYAML's YAML 1.1 resolver, less the two implicit tags that change a scalar from what the author wrote.
   *
   *   - **Timestamps.** The stock resolver turns an unquoted `2026-07-28` into a `java.util.Date`, and it also turns an
   *     offset-free `2026-09-23T10:00:00` into a UTC instant, so a value that OKF v0.3 §5 calls malformed would pass.
   *     Without the tag, every timestamp-like scalar stays the exact string written, quoted or not, and
   *     `KbCheck.parseInstant` reads it under OKF's rules.
   *   - **Leading-zero octal.** YAML 1.1 reads an unquoted `0043` as octal 35, so `superseded_by: 0043` named record
   *     0035. YAML 1.2's core schema, which OKF names, has no such form. A numeral with a leading zero stays a string.
   *
   * Every other implicit tag (booleans, decimal and hexadecimal integers, floats, nulls, merge keys) is kept.
   */
  private final class AsWrittenResolver extends Resolver:
    override protected def addImplicitResolvers(): Unit =
      addImplicitResolver(Tag.BOOL, Resolver.BOOL, "yYnNtTfFoO", 10)
      addImplicitResolver(Tag.INT, AsWrittenResolver.Int, "-+0123456789")
      addImplicitResolver(Tag.FLOAT, Resolver.FLOAT, "-+0123456789.")
      addImplicitResolver(Tag.MERGE, Resolver.MERGE, "<", 10)
      addImplicitResolver(Tag.NULL, Resolver.NULL, "~nN\u0000", 10)
      addImplicitResolver(Tag.NULL, Resolver.EMPTY, null, 10)

  private object AsWrittenResolver:
    /** SnakeYAML's `Resolver.INT` without its base-8 alternative. */
    val Int: java.util.regex.Pattern = java.util.regex.Pattern.compile(
      "^(?:[-+]?0b_*[0-1][0-1_]*|[-+]?(?:0|[1-9][0-9_]*)|[-+]?0x_*[0-9a-fA-F][0-9a-fA-F_]*|[-+]?[1-9][0-9_]*(?::[0-5]?[0-9])+)$"
    )

  private def newYaml(): Yaml =
    val opts = LoaderOptions()
    opts.setAllowDuplicateKeys(false)
    val dumper = DumperOptions()
    Yaml(SafeConstructor(opts), Representer(dumper), dumper, opts, AsWrittenResolver())

  // ------------------------------------------------------------ pure parsing

  /**
   * Splits a leading `---` fenced YAML block off the front of a document.
   *
   * Returns `(rawFrontmatterOrNone, body)`. A document with no leading fence yields `(None, wholeText)`.
   */
  def splitFrontmatter(text: String): (Option[String], String) =
    val normalized = text.replace("\r\n", "\n")
    if !normalized.startsWith("---\n") then (None, normalized)
    else
      val rest = normalized.drop(4)
      findClosingFence(rest) match
        case Some(i) => (Some(rest.take(i)), rest.drop(i).dropWhile(_ != '\n').drop(1))
        case None    => (None, normalized)

  private def findClosingFence(s: String): Option[Int] =
    var idx                 = 0
    var result: Option[Int] = None
    var done                = false
    while !done && !result.isDefined do
      val lineEnd = s.indexOf('\n', idx) match
        case -1 => s.length
        case n  => n
      if s.substring(idx, lineEnd).trim == "---" then result = Some(idx)
      else if lineEnd >= s.length then done = true
      else idx = lineEnd + 1
    result

  /** Parses a YAML frontmatter block. Returns Left with the parser message when the YAML is malformed. */
  def parseFrontmatter(raw: String): Either[String, Frontmatter] =
    try
      newYaml().load[Object](raw) match
        case null                   => Right(Frontmatter.Empty)
        case m: java.util.Map[?, ?] =>
          Right(Frontmatter(m.asScala.toMap.map((k, v) => k.toString -> v.asInstanceOf[Any])))
        case other => Left(s"frontmatter is ${other.getClass.getSimpleName}, expected a mapping")
    catch case e: Exception => Left(Option(e.getMessage).getOrElse(e.toString).linesIterator.next())

  private def lineOf(node: Node): Int =
    var cur: Node | Null = node
    var line             = 0
    while cur != null && line == 0 do
      val spans = cur.getSourceSpans
      if spans != null && !spans.isEmpty then line = spans.get(0).getLineIndex + 1
      cur = cur.getParent
    line

  private def linkText(link: Link): String =
    val sb = StringBuilder()
    link.accept(new AbstractVisitor:
      override def visit(t: Text): Unit = sb.append(t.getLiteral))
    sb.toString

  /**
   * Extracts every inline link from a markdown body, with 1-based line numbers.
   *
   * `frontmatterLines` shifts line numbers so they refer to the original file rather than the stripped body.
   */
  def extractLinks(body: String, frontmatterLines: Int): Seq[LinkRef] =
    val doc = parser.parse(body)
    val out = collection.mutable.ArrayBuffer.empty[LinkRef]
    doc.accept(new AbstractVisitor:
      override def visit(l: Link): Unit =
        out += LinkRef(linkText(l), l.getDestination, lineOf(l) + frontmatterLines)
        visitChildren(l))
    out.toSeq

  def kindOf(rel: Seq[String]): DocKind =
    rel.lastOption match
      case Some("log.md")   => DocKind.Log
      case Some("index.md") => if rel.length == 1 then DocKind.RootIndex else DocKind.SubIndex
      case _                => DocKind.Concept

  /** Builds a Doc from already-read text — the pure core of `loadDoc`. */
  def parseDoc(file: Path, bundleRoot: Path, text: String): Doc =
    val (rawFm, body) = splitFrontmatter(text)
    val parsed        = rawFm.map(parseFrontmatter)
    val fmLines       = rawFm.map(_.count(_ == '\n') + 2).getOrElse(0)
    val rel           = KbPath.segmentsUnder(file, bundleRoot).getOrElse(file.parts.lastOption.toSeq)
    Doc(
      file = file,
      bundleRoot = bundleRoot,
      rel = rel,
      kind = kindOf(rel),
      frontmatter = parsed.flatMap(_.toOption),
      hasFrontmatterBlock = rawFm.isDefined,
      frontmatterError = parsed.collect { case Left(e) => e },
      body = body,
      links = extractLinks(body, fmLines),
      frontmatterLines = fmLines
    )

  // ------------------------------------------------------------------- I/O

  def isMarkdown(p: Path): Boolean = p.parts.lastOption.exists(_.endsWith(".md"))

  def loadDoc(file: Path, bundleRoot: Path): Doc < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      file.read.map(parseDoc(file, bundleRoot, _))
    }

  private def isBundleRoot(dir: Path): Boolean < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      val idx = dir / "index.md"
      idx.exists.map {
        case false => false
        case true  =>
          idx.read.map { text =>
            splitFrontmatter(text)._1.flatMap(parseFrontmatter(_).toOption).exists(_.has("okf_version"))
          }
      }
    }

  /** Finds bundle roots under `start`, not descending into a bundle once one is found. */
  def findBundleRoots(start: Path): Chunk[Path] < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      start.exists.map {
        case false => Chunk.empty[Path]
        case true  =>
          isBundleRoot(start).map {
            case true  => Chunk(start)
            case false =>
              start.list.map { entries =>
                Kyo.foreach(entries) { e =>
                  e.isDirectory.map {
                    case true  => findBundleRoots(e)
                    case false => Chunk.empty[Path]
                  }
                }.map(_.flattenChunk)
              }
          }
      }
    }

  /**
   * Every markdown file at or below `dir`.
   *
   * Recurses with `list` rather than `walk`: `walk` is a stream and drags `Async` and `Scope` into every caller's
   * effect row, which buys nothing for directory trees this small.
   */
  def markdownUnder(dir: Path): Chunk[Path] < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      dir.list.map { entries =>
        Kyo.foreach(entries) { e =>
          e.isDirectory.map {
            case true  => markdownUnder(e)
            case false => if isMarkdown(e) then Chunk(e) else Chunk.empty[Path]
          }
        }.map(_.flattenChunk)
      }
    }

  /** Every file at or below `dir` that is *not* markdown — the mirrored assets of a sync bundle. */
  def nonMarkdownUnder(dir: Path): Chunk[Path] < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      dir.exists.map {
        case false => Chunk.empty[Path]
        case true  =>
          dir.list.map { entries =>
            Kyo.foreach(entries) { e =>
              e.isDirectory.map {
                case true  => nonMarkdownUnder(e)
                case false => if isMarkdown(e) then Chunk.empty[Path] else Chunk(e)
              }
            }.map(_.flattenChunk)
          }
      }
    }

  /**
   * The `root:` of a bundle's `sync.yaml`, as path segments, when the bundle mirrors an upstream repository.
   *
   * Read here rather than in KbSync because loading has to know which files are vendored before anything else can, and
   * KbSync sits downstream of this file.
   */
  def mirrorSegments(bundleRoot: Path): Option[Seq[String]] < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      val manifest = bundleRoot / "sync.yaml"
      manifest.exists.map {
        case false => (None: Option[Seq[String]])
        case true  =>
          manifest.read.map { raw =>
            val root =
              try
                newYaml().load[Object](raw) match
                  case m: java.util.Map[?, ?] =>
                    m.asScala.toMap.map((k, v) => k.toString -> v).get("root").collect { case s: String => s }
                  case _ => None
              catch case _: Exception => None
            Some(root.getOrElse("sources").split("/").filter(_.nonEmpty).toSeq)
          }
      }
    }

  def loadBundle(root: Path, kbRoot: Path): Bundle < (Sync & Abort[Throwable]) =
    for
      mirror     <- mirrorSegments(root)
      files      <- markdownUnder(root)
      loaded     <- Kyo.foreach(files)(loadDoc(_, root))
      assetFiles <- mirror match
        case None       => (Chunk.empty[Path]: Chunk[Path] < (Sync & Abort[Throwable]))
        case Some(segs) => nonMarkdownUnder(segs.foldLeft(root)(_ / _))
    yield
      val segs = KbPath.segmentsUnder(root, kbRoot / "bundles").getOrElse(root.parts.lastOption.toSeq)
      val isVendored: Doc => Boolean =
        d => mirror.exists(m => d.rel.length > m.length && d.rel.startsWith(m))
      // Inside the mirror, `index.md` and `log.md` are upstream's own files and carry upstream's own frontmatter.
      // OKF reserves those names for the *bundle*, so the reservation stops at the mirror boundary.
      val docs   = loaded.map(d => if isVendored(d) then d.copy(vendored = true, kind = DocKind.Concept) else d)
      val sorted = docs.sortBy(_.rel.mkString("/"))
      val assets = assetFiles.map { f =>
        Asset(f, root, KbPath.segmentsUnder(f, root).getOrElse(f.parts.lastOption.toSeq))
      }.sortBy(_.rel.mkString("/")).toSeq
      Bundle(
        root = root,
        name = root.parts.lastOption.getOrElse("?"),
        group = Option.when(segs.length > 1)(segs.dropRight(1).mkString("/")),
        index = sorted.find(_.kind == DocKind.RootIndex).getOrElse(
          sys.error(s"${KbPath.render(root)} has no root index.md")
        ),
        log = sorted.find(d => d.kind == DocKind.Log && d.rel.length == 1),
        subIndexes = sorted.filter(_.kind == DocKind.SubIndex),
        concepts = sorted.filter(_.isConcept),
        assets = assets,
        mirror = mirror,
        subLogs = sorted.filter(d => d.kind == DocKind.Log && d.rel.length > 1)
      )

  /** Loads the whole knowledge base rooted at `kbRoot` — the directory holding `bundles/`. */
  def load(kbRoot: Path): Kb < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      val bundlesDir = kbRoot / "bundles"
      for
        roots   <- findBundleRoots(bundlesDir)
        bundles <- Kyo.foreach(roots.sortBy(_.parts.mkString("/")))(loadBundle(_, kbRoot))
        present <- bundlesDir.exists
        allMd   <-
          if present then markdownUnder(bundlesDir) else (Chunk.empty[Path]: Chunk[Path] < (Sync & Abort[Throwable]))
      yield
        val claimed = bundles.map(_.root)
        // A README.md in a grouping directory is expected and correct — it is how a group announces itself without
        // being mistaken for a bundle root.
        val strays = allMd
          .filterNot(p => claimed.exists(r => KbPath.isUnder(p, r)))
          .filterNot(_.parts.lastOption.contains("README.md"))
        Kb(kbRoot, bundles.toSeq, strays.toSeq)
    }

  /** Resolves a link destination to a path, or None when it is external or an anchor. */
  def resolveLink(doc: Doc, link: LinkRef): Option[Path] =
    if link.isExternal || link.isAnchorOnly || link.dest.isEmpty then None
    else
      val dest = link.dest.takeWhile(_ != '#')
      if dest.isEmpty then None
      else if dest.startsWith("/") then Some(doc.bundleRoot / dest.stripPrefix("/"))
      else
        // Relative to the containing directory, resolving any `..` segments.
        //
        // Built up from the directory Path rather than from a rebuilt segment list: an absolute path's leading empty
        // segment was being dropped along with `.` and `""`, quietly turning every resolved relative link into a
        // relative path that could never exist. Nothing caught it because authored concepts link bundle-relative.
        val dir      = Path(doc.file.parts.dropRight(1)*)
        val resolved = dest.split('/').foldLeft(dir) { (acc, seg) =>
          seg match
            case "." | "" => acc
            case ".."     => Path(acc.parts.dropRight(1)*)
            case s        => acc / s
        }
        Some(resolved)

/**
 * How a register record names the record that replaced it, read the same way by both registers.
 *
 * OKF v0.3 §5.4 defines `superseded_by` as a path, and reads it only with `status: deprecated`. The id stays the
 * record's identity; only the reference is a path, so that an OKF consumer outside this tooling can follow it.
 */
enum SuccessorRef:
  /** The OKF form. `file` is where the path points, or None when it is a URL and so points at no record. */
  case ByPath(written: String, file: Option[Path])

  /** A bare record id, the form the registers used before OKF v0.3. Accepted for one release, with a warning. */
  case ById(written: String, id: String)

object SuccessorRef:
  def of(d: Doc): Option[SuccessorRef] = d.fm.supersededBy.map { raw =>
    raw.toIntOption.filter(_ => raw.forall(_.isDigit)) match
      case Some(n) => ById(raw, f"$n%04d")
      case None    => ByPath(raw, KbStore.resolveLink(d, LinkRef("", raw, 1)))
  }

/**
 * The `superseded_by` rules, shared by the intent and decision registers.
 *
 * `records` is every record of the same register in the same bundle, because a path to any other file does not name a
 * successor. `R` is the register's own record type.
 */
final class Supersession[R](records: Seq[R], doc: R => Doc, id: R => String):

  private def targets(ref: SuccessorRef): Seq[R] = ref match
    case SuccessorRef.ByPath(_, file) =>
      // Compared as rendered paths: a nested destination arrives as one segment holding a `/`, a listed file as several.
      file.map(KbPath.render).toSeq.flatMap(f => records.filter(r => KbPath.render(doc(r).file) == f))
    case SuccessorRef.ById(_, wanted) => records.filter(id(_) == wanted)

  /** The records that `superseded_by` names. More than one only when a legacy id is itself ambiguous. */
  def successors(r: R): Seq[R] = SuccessorRef.of(doc(r)).toSeq.flatMap(targets)

  /**
   * What any record with `superseded_by` owes, whatever state it is in. `unknownCheck` and `noun` are the register's
   * own name for the finding and for its records.
   */
  def findings(where: String, r: R, unknownCheck: String, noun: String): Seq[Finding] =
    SuccessorRef.of(doc(r)).toSeq.flatMap { ref =>
      val named = targets(ref)

      val unknown = Option.when(named.isEmpty) {
        val written = doc(r).fm.supersededBy.getOrElse("")
        Finding(
          Severity.Error,
          unknownCheck,
          where,
          Some(1),
          s"`superseded_by: $written` names no $noun in this bundle",
          Some("write the path of the successor record, e.g. /0043-some-slug.md")
        )
      }

      val notDeprecated = Option.when(!doc(r).fm.status.contains("deprecated")) {
        Finding(
          Severity.Error,
          "superseded-by-not-deprecated",
          where,
          Some(1),
          "`superseded_by` is set without `status: deprecated`, and OKF consumers read `superseded_by` only with `status: deprecated`",
          Some("add `status: deprecated`")
        )
      }

      val legacyId = ref match
        case SuccessorRef.ById(written, _) if named.nonEmpty =>
          val paths = named.map(t => s"`superseded_by: ${doc(t).bundlePath}`").mkString(" or ")
          Some(Finding(
            Severity.Warn,
            "superseded-by-id",
            where,
            Some(1),
            s"`superseded_by: $written` is a record id, and OKF reads the value as a path; write $paths",
            Some("ids are accepted for one release only")
          ))
        case _ => None

      Seq(unknown, notDeprecated, legacyId).flatten
    }
