# morphir-knowledge-hosting

The operations on an [Open Knowledge Format](https://github.com/open-knowledge-format/open-knowledge-format) knowledge
base for any program that hosts one: a command-line tool, a desktop, a server or an agent process. The host supplies the
access to the files, and this library supplies the operations. There are two: a check, and a new id for a record.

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

## Give a record a new id

The file name of a decision record or an intent starts with its id. A `RecordEditor` plans another id for one record, for
example one with a prefix:

```scala
val records = Map(
  "kb/acme/index.md" ->
    "---\nokf_version: \"0.3\"\nrecord_prefixes: {KB: The tool}\n---\n\n# Acme\n\n* [0001](0001-use-yaml.md)\n",
  "kb/acme/0001-use-yaml.md" -> "---\ntype: Decision Record\nstate: Accepted\n---\n\n# 0001: Use YAML\n"
)

def giveNewId(
    store: KnowledgeStore,
    request: NewIdRequest
): NewIdPlan < (Abort[HostingException | RecordEditException] & Async) =
  for
    editor <- Env.run(store: KnowledgeReader)(RecordEditor.live)
    plan   <- editor.planNewId(request)
    _      <- store.commit(plan.edits)
    _      <- editor.verify(plan)
  yield plan

// With NewId.Next for the prefix KB, the plan has these changes, and deletes 0001-use-yaml.md:
//   KB-0001-use-yaml.md:4   + former_ids: ["0001"]
//   KB-0001-use-yaml.md:7   # 0001: Use YAML         is now  # KB-0001: Use YAML
//   index.md:8              * [0001](0001-use-yaml.md) is now  * [KB-0001](KB-0001-use-yaml.md)
```

A plan writes nothing, so a host can show it first. It changes the file name, the first heading, and each reference to the
record in the authored documents: links, `superseded_by`, `supersedes`, `capability`, `resource` and the `resource` of a
source. The old id stays in `former_ids`, so that a person who knows only the old one finds the record.

There is a plan only when it is safe:

- Every reference of the knowledge base must name the same document afterwards. The editor compares them all, also those that
  no rule checks and those in mirrored documents. It does not change a link with a definition or a file name with `%` escapes,
  so it refuses the plan for them, and the error has the line.
- No `CheckPlan` of the request may report more than before. Old findings do not matter.
- An id is refused when a record has or had it, or when its prefix is not registered.

`plan.mentions` has the lines that still have the old file name or the old id. The plan does not change them, because only a
person knows what “intent 0036” means in a sentence.

## What the host supplies

| Capability | What it answers | Implementations here |
| --- | --- | --- |
| `KnowledgeReader` | the files of the knowledge directory, and which other paths of the store exist | `memory`, `disk` |
| `KnowledgeStore` | the same, and it writes Markdown files of the knowledge directory | `memory`, `disk` |
| `SourceHistory` | which commit a repository is at, and whether it has a path | `none`, `checkouts` |

Each one is a trait whose methods return Kyo effects, so a host can write its own. An editor can put its unsaved texts
over those on disk. Each constructor also has a form that gives a `Layer`. A check asks for one snapshot, and all its
answers come from it. No capability of a check can write, and a plan of edits needs only a reader.

`KnowledgeReader.disk` reads only regular files, and goes through no symbolic link below the knowledge directory. A link
in a document to a path outside that directory resolves only when its real path is inside the store.

`KnowledgeStore.disk` writes only when every file of the knowledge directory is as it was when the plan was made. It
replaces each file in one step and deletes last. A disk has no such step for several files, so the error of a failed commit
lists the files that are already changed. Keep the old texts where you can restore them, for example in git.

`SourceHistory.checkouts` looks for `<owner>/<repository>` below a directory and runs `git`. `SourceHistory.none` turns
the checks of pinned sources off.

The library is for the JVM, Scala.js and Scala Native. On Scala.js, the stores over memory, the checks and the editor need no
Node modules. The disk and the checkouts do, so an application that uses them needs a module kind that can import them.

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

A record that got its id later lists the earlier ones, such as `former_ids: ["0036"]`.

`RecordProfile.decisions` and `RecordProfile.intents` are the registers, for a host that shows the records. Give the
profile the `MirrorPolicy` of the plan, so that copied records have no part in the ids of your own.

## Artifact

`org.finos.morphir::morphir-knowledge-hosting` — JVM, Scala.js, and Scala Native.
