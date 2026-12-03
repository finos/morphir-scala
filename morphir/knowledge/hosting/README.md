# morphir-knowledge-hosting

The operations on an [Open Knowledge Format](https://github.com/open-knowledge-format/open-knowledge-format) knowledge
base for any program that hosts one: a command-line tool, a desktop, a server or an agent process. The host supplies the
access to the files, and this library supplies the operations. The first operation is a check.

The documents, the links, the rules and the registers are those of
[`morphir-knowledge-okf`](../okf/README.md), which has no effects. This library adds the effects.

## Check a knowledge base

```scala
import kyo.*
import morphir.knowledge.hosting.*
import morphir.knowledge.okf.*

val files = Map(
  "kb/acme/index.md" -> "---\nokf_version: \"0.3\"\n---\n\n# Acme\n\n* [Use YAML](0001-use-yaml.md) - We use YAML.\n",
  "kb/acme/0001-use-yaml.md" ->
    """---
      |type: Decision Record
      |title: Use YAML
      |description: We use YAML.
      |state: Done
      |decided: 2026-12-02
      |---
      |
      |See the [guide](../../docs/guide.md).
      |""".stripMargin,
  "docs/guide.md" -> "# Guide\n"
)

val reader: Result[OkfError, KnowledgeReader] =
  for
    directory <- StorePath.parse("kb")
    texts     <- Result.collect(files.toSeq.map((path, text) => StorePath.parse(path).map(parsed => (parsed, text))))
  yield KnowledgeReader.memory(directory, texts.toMap)

val plan = CheckPlan(
  RulePlan.merge(
    base = Chunk(RuleSets.okfV03Conformance, RuleSets.advisory),
    policy = PolicyLayer(sources = Chunk(RuleSource.FromProfile(RecordProfile(Set(RecordType.Decision)))))
  )
)

val checked: CheckResult < (Env[KnowledgeReader] & Env[SourceHistory] & Abort[HostingException] & Async) =
  KnowledgeChecks.live.map(_.check(plan))

// With this reader and SourceHistory.none, the report has one finding:
//   error kb/acme/0001-use-yaml.md:5 decision-state-unknown
```

A `CheckResult` has the `Report` and the `Knowledge` that it is about. `knowledge.pathOf(key)` gives the file of a
finding about a document.

## What the host supplies

| Capability | What it answers | Implementations here |
| --- | --- | --- |
| `KnowledgeReader` | the files of the knowledge directory, and which other paths of the store exist | `memory`, `disk` |
| `SourceHistory` | which commit a repository is at, and whether it has a path | `none`, `checkouts` |

Each one is a trait whose methods return Kyo effects, so a host can write its own. An editor can put its unsaved texts
over those on disk. Each constructor also has a form that gives a `Layer`. A check asks for one snapshot, and all its
answers come from it. No capability of a check can write.

`KnowledgeReader.disk` reads only regular files, and goes through no symbolic link below the knowledge directory. A link
in a document to a path outside that directory resolves only when its real path is inside the store.

`SourceHistory.checkouts` looks for `<owner>/<repository>` below a directory and runs `git`. `SourceHistory.none` turns
the checks of pinned sources off.

The library is for the JVM, Scala.js and Scala Native. On Scala.js, the readers over memory and the checks need no Node
modules. The disk reader and the checkouts do, so an application that uses them needs a module kind that can import them.

## What the host decides

A `CheckPlan` has the rules, their severities and the profiles, as a `RulePlan`. It can also have:

- an instant for the rules about time. Without one, the check reads Kyo's `Clock`.
- a `MirrorPolicy`: the trees that are copied from another repository, and the rules that apply there. In such a tree, an
  `index.md` or a `log.md` is an ordinary document.

A directory whose `index.md` has `okf_version` is a bundle, and its label is its path below the knowledge directory. A
Markdown file outside the bundles is a stray, except a `README.md`.

## Decisions and intents

`RecordProfile` has the rules for two registers. The scaladoc lists them.

- **Decision records** have the type `Decision Record`. They say why something is as it is. A later record supersedes an
  earlier one, and nobody edits it.
- **Intents** have the type `Intent`, in a bundle whose root index has `intent: true`. They are work that a project means
  to do, with a state.

The file name of a record starts with its id, such as `0002` or `UI-0002`. The root index of the bundle registers each
prefix with a text that says what it is for:

```yaml
okf_version: "0.3"
record_prefixes:
  UI: Screens, components and their hosts
```

`RecordProfile.decisions` and `RecordProfile.intents` are the registers, for a host that shows the records. Give the
profile the `MirrorPolicy` of the plan, so that copied records have no part in the ids of your own.

## Artifact

`org.finos.morphir::morphir-knowledge-hosting` — JVM, Scala.js, and Scala Native.
