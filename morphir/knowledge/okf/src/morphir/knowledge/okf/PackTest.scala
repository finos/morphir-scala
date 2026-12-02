package morphir.knowledge.okf

import kyo.*

import scala.annotation.tailrec

/**
 * A finding that a [[PackTest]] expects.
 *
 * @param path
 *   the path of the document from its bundle root. It starts with `/`, as [[DocKey.path]] does.
 * @param line
 *   the line of the finding. Without one, a finding on any line is right.
 */
final case class ExpectedFinding(rule: RuleName, path: String, line: Maybe[Int] = Absent) derives CanEqual:

  private[okf] def isMetBy(actual: ExpectedFinding): Boolean =
    rule == actual.rule && path == actual.path && (line.isEmpty || line == actual.line)

/**
 * A test case of a [[RulePack]]: a fixture, and the findings that the rules of the pack must give for it.
 *
 * The library reads no files. The caller reads the bundle at [[fixturePath]], validates it with [[RulePack.profile]],
 * and gives the findings to [[compare]].
 *
 * @param fixture
 *   the directory of the fixture bundle, relative to the file of the pack
 * @param line
 *   where the case starts in the pack
 */
final case class PackTest(fixture: String, expect: Chunk[ExpectedFinding], line: Int) derives CanEqual:

  /**
   * The directory of the fixture, relative to whatever the path of the pack is relative to. `/` and `\` both separate
   * directories, and the result has `/`.
   */
  def fixturePath(origin: PackOrigin): String =
    val directory = PackTest.slashes(origin.value)
    val path      = PackTest.slashes(fixture)
    val whole     = if path.startsWith("/") then path else directory.take(directory.lastIndexOf('/') + 1) + path
    val start     = if whole.startsWith("/") then "/" else ""
    val segments  = OkfPath.normalize(OkfPath.segments(whole))
    if start.isEmpty && segments.isEmpty then "." else segments.mkString(start, "/", "")

  /**
   * Compares the findings of a fixture run with the expected ones.
   *
   * Only findings of the rules of `pack` about documents count. Each finding meets at most one expectation, and those
   * with a line choose first, so that an expectation without one does not take the finding that another one needs.
   */
  def compare(pack: RulePack, findings: Chunk[Finding]): TestOutcome =
    val own    = pack.rules.map(_.name).toSet
    val actual = findings.filter(finding => own.contains(finding.rule)).flatMap(finding =>
      finding.subject.document.map(key => ExpectedFinding(finding.rule, key.path, finding.line)).toChunk
    )

    /** Takes one finding away for each expectation. `missing` has those without one, by their place in `expect`. */
    @tailrec def loop(
        rest: List[(ExpectedFinding, Int)],
        left: List[ExpectedFinding],
        missing: Set[Int]
    ): TestOutcome =
      rest match
        case Nil => TestOutcome(expect.zipWithIndex.collect { case (one, at) if missing(at) => one }, Chunk.from(left))
        case (next, at) :: tail =>
          left.indexWhere(next.isMetBy) match
            case -1    => loop(tail, left, missing + at)
            case index => loop(tail, left.patch(index, Nil, 1), missing)

    val (withLine, anyLine) = expect.zipWithIndex.toList.partition((expected, _) => expected.line.isDefined)
    loop(withLine ++ anyLine, actual.toList, Set.empty)

object PackTest:

  private def slashes(path: String): String = path.replace('\\', '/')

/**
 * The difference between the findings of a fixture run and those that a [[PackTest]] expects.
 *
 * @param missing
 *   the expectations that no finding met
 * @param unexpected
 *   the findings that met no expectation, in the form in which a test case writes them
 */
final case class TestOutcome(missing: Chunk[ExpectedFinding], unexpected: Chunk[ExpectedFinding]) derives CanEqual:

  /** Whether the run gave the expected findings and no others. */
  def passed: Boolean = missing.isEmpty && unexpected.isEmpty
