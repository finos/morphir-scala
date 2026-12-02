package morphir.knowledge.okf

import kyo.*

/**
 * Everything that a [[Rule]] can read.
 *
 * @param knowledge
 *   the documents to check. A caller can run a rule on one bundle only with a context that holds only that bundle and
 *   the whole graph.
 * @param graph
 *   the links, which validation builds one time for all rules
 * @param now
 *   the one instant of the run
 */
final case class ValidationContext(
    knowledge: Knowledge,
    graph: Graph,
    now: Instant,
    vocabulary: Vocabulary,
    options: OkfOptions
)

/**
 * One check: a name, a default severity, and a pure function from a context to issues.
 *
 * A rule needs no effect, because the context has all of its inputs. The caller can change its severity or turn it off
 * by name with a [[ValidationConfig]].
 */
final case class Rule(name: RuleName, severity: Severity, check: ValidationContext => Chunk[Issue])

/** Rules that belong together. The name is for people. */
final case class RuleSet(name: String, rules: Chunk[Rule])
