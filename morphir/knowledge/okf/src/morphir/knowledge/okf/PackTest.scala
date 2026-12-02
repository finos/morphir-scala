package morphir.knowledge.okf

import kyo.*

/**
 * A finding that a [[PackTest]] expects.
 *
 * @param path
 *   the path of the document from its bundle root. It starts with `/`, as [[DocKey.path]] does.
 * @param line
 *   the line of the finding. Without one, a finding on any line is right.
 */
final case class ExpectedFinding(rule: RuleName, path: String, line: Maybe[Int] = Absent) derives CanEqual

/**
 * A test case of a [[RulePack]]: a fixture, and the findings that the rules of the pack must give for it.
 *
 * @param fixture
 *   the directory of the fixture bundle, relative to the file of the pack
 * @param line
 *   where the case starts in the pack
 */
final case class PackTest(fixture: String, expect: Chunk[ExpectedFinding], line: Int) derives CanEqual
