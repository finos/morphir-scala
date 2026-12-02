package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.Fixtures.*

/** Packs that more than one suite needs. */
object PackFixtures:

  val origin: PackOrigin = packOrigin("rules/decisions.yaml")

  def packOrigin(path: String): PackOrigin = get(PackOrigin.parse(path))

  def field(text: String): FieldKey = get(FieldKey.parse(text))

  def pack(text: String): RulePack = get(RulePack.parse(origin, text))

  /** The line and the problem of a text that is not a pack. */
  def refusal(text: String): Maybe[(Int, PackProblem)] =
    RulePack.parse(origin, text).failure.map(error => (error.line, error.problem))

  /** A pack with one rule `r`, where `body` has the lines after its name. The first of them is line 4. */
  def oneRule(body: String): String = s"pack: p\nrules:\n  - name: r\n$body"

  /**
   * The format example of mission-control v0.3.0, `pkgs/okf/packs/README.mbt.md`, copied without a change. It has every
   * key of the format.
   */
  val formatExample: String =
    """pack: team-decisions            # the pack name (required)
      |description: Rules for decision records
      |vocabulary:                      # frontmatter keys that validation then knows
      |  - key: owner
      |    description: The team that owns the decision
      |    values: [platform, data]     # optional allowed values
      |rules:
      |  - name: decision-needs-owner   # kebab case, unique in the pack
      |    description: Each decision names its owner.
      |    severity: error              # error, warn or info; the default is warn
      |    select: { type: Decision }   # type, status, tag, bundle, or any frontmatter key
      |    require: { fields: [owner] } # the check (exactly one, see below)
      |    overridable: false           # in a configuration pack: bundles and flags may lower or turn it off
      |    replaces: other-rule         # turns off that rule in the layers below
      |tests:
      |  - fixture: fixtures/missing-owner   # relative to the pack file
      |    expect:
      |      - { rule: decision-needs-owner, path: /decisions/0001.md, line: 1 }
      |""".stripMargin

  /** The example of the okf-rule-packs specification. */
  val specExample: String =
    """pack: team-decisions
      |vocabulary:
      |  - { key: owner, description: The team that owns the decision }
      |rules:
      |  - name: decision-needs-owner
      |    severity: error
      |    select: { type: Decision }
      |    require: { fields: [owner, status] }
      |  - name: unique-decision-titles
      |    select: { type: Decision }
      |    unique: title
      |tests:
      |  - fixture: fixtures/missing-owner
      |    expect:
      |      - { rule: decision-needs-owner, path: /decisions/0001.md }
      |""".stripMargin
