package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

/** The sample bundles that the OKF project publishes for v0.3. `test/fixtures/README.md` says where they come from. */
class SampleBundleTests extends Test[Any]:

  private val names = List("acme_retail", "crypto_bitcoin", "ga4", "stackoverflow")

  /** The instant at which mission-control records its own results, so that `stale_after` does not depend on today. */
  private val recordedAt = instant("2026-10-23T00:00:00Z")

  private val fixtures: Path =
    val configured = Flag[String]("morphir.okf.fixtures", "")
    if configured.nonEmpty then Path(configured)
    else
      throw IllegalStateException(
        "morphir.okf.fixtures is unset. Mill sets it from MorphirOkfFixturesEnv and MorphirOkfFixturesJsEnv. Outside " +
          "Mill, pass the absolute path of morphir/knowledge/okf/test/fixtures."
      )

  /** Every file below `directory`, by its path from there. */
  private def read(directory: Path, prefix: String = ""): Chunk[(String, String)] < (Sync & Abort[Throwable]) =
    Path.runReadOnly {
      directory.list.map(entries =>
        Kyo.foreach(entries) { entry =>
          val path = prefix + entry.parts.last
          entry.isDirectory.map {
            case true  => read(entry, s"$path/")
            case false => entry.read.map(text => Chunk((path, text)))
          }
        }.map(_.flattenChunk)
      )
    }

  private val samples: Knowledge < (Sync & Abort[Throwable]) =
    Kyo.foreach(names)(name =>
      read(fixtures / "okf-samples" / name).map(files => placed(name, s"bundles/$name", files*))
    ).map(bundles => knowledge(bundles*))

  private def show(finding: Finding): String =
    val where = finding.subject match
      case FindingSubject.Document(document) => s"${document.bundle.value}:${document.path}"
      case other                             => other.toString
    s"${finding.severity} $where ${finding.line.fold("-")(_.toString)} ${finding.rule.value}: ${finding.message}"

  "the sample bundles" - {

    "have all their concepts" in
      samples.map { all =>
        assert(all.concepts.size == 53)
        assert(all.invalidDocuments.isEmpty)
      }

    "conform to OKF v0.3" in
      samples.map { all =>
        val report = Okf.validateAt(recordedAt, all, Chunk(RuleSets.okfV03Conformance))
        assert(report.findings.isEmpty, report.findings.map(show).mkString("\n"))
      }

    "give the recorded advisory findings" in
      Path.runReadOnly((fixtures / "advisory-findings.txt").read).map { recorded =>
        samples.map { all =>
          val found = Okf.validateAt(recordedAt, all, Chunk(RuleSets.advisory)).findings.map(show)
          assert(found == Chunk.from(recorded.linesIterator), found.mkString("the findings are now:\n", "\n", "\n"))
        }
      }
  }
