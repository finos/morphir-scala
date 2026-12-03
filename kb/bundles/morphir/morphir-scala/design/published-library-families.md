---
type: Design Note
title: Published library families
description: "The narrative home for kit, connector, appkit, langkit markdown, and knowledge/okf: taxonomy, first modules, and the CommonMark and Native HTTP questions."
tags: [modules, kit, connector, appkit, knowledge, langkit]
status: draft
---

# Published library families

The capability this note tracks: Morphir publishes general-purpose libraries beside its IR tooling, in five families whose mill paths and artifacts a reader can predict. The taxonomy is settled in
[decision 0013](/decisions/0013-published-library-families.md). This note is the narrative home for delivering the first three modules and for the questions that still move: full CommonMark and live HTTP on Scala Native.

```mermaid
flowchart LR
  subgraph connectorFam [connector]
    gh["github GraphQL client"]
  end
  subgraph langkitFam [langkit]
    mdCore["markdown/core: parser and trees"]
    mdCompiler["markdown writers: kyo-ui and scalatags"]
  end
  subgraph knowledgeFam [knowledge]
    okf["okf model, validation and ingest"]
    hosting["hosting: checks for any host"]
  end
  mdCore -->|"AST and Compiler algebra"| mdCompiler
  mdCore -->|"bodies"| okf
  gh -->|"issues PRs discussions"| okf
  okf -->|"documents and rules"| hosting
```

**Figure 1:** proposed first skeletons and the dependency edges they use. Markdown splits into a core and a compiler, and only the compiler takes `kyo-ui`. Appkit publishes `SecretStore` at `morphir/appkit`.

## Why this is in flight

Kit already exists and means one thing: a bridge to a Scala library Morphir builds on, with no Morphir types, on JVM, JS, and Native. GitHub, markdown, Electron, and Codeium were going to land somewhere. Putting them in kit would empty that rule. Putting them in `contrib/` would hide first-class work in a parking lot. The families in decision 0013 are the place.

The first skeletons exist so GitHub, markdown, and OKF work can proceed in parallel. They compile, test, and mix `MorphirPublishModule`. Tests do not call `api.github.com`. Markdown parses a CommonMark block subset. OKF parses documents and in-memory bundles, and the hosting library loads `kb/` from disk.

## Constraints that stay

Published libraries are Kyo. No published module has ZIO on its runtime classpath. No ZIO-to-Kyo adapter.
See [decision 0005](/decisions/0005-bridge-nothing-between-zio-and-kyo.md).

The classic ZIO family (root `morphir`, `interop/zio`, `interop/borer`, `model/lowering`, `runtime.classic`, `tools`
and `tests`) is gone. 0.5.0-M12 published it with a deprecation notice
([intent 0042](../../../intent/0042-deprecate-the-classic-zio-based-morphir-library.md)), and 0.5.0-M13 stopped
publishing it ([intent 0043](../../../intent/0043-remove-the-classic-zio-based-morphir-library.md)). Versions already
on Maven Central stay there. A family retires in that order: a deprecation notice in one released milestone, then
removal in a later one.

`contrib/` is not a destination. `morphir/toolkit` was removed with the classic family and is not a namespace to revive.

Public APIs in the new modules use `kyo.Maybe` and typed failure. Pure decode uses `kyo.Result`. Effectful listing uses `Abort` and `Async`. Types that must not exist are `Option` and `Either` in those signatures. Tests use kyo-test. Case classes are `final`.

## First skeletons

### `morphir/connector/github`

Artifact `org.finos.morphir::morphir-connector-github`. Package `morphir.connector.github`. JVM, JS, and Native.

The module holds GitHub-shaped types (issue, pull request, discussion), a redacted token class, a typed error ADT
(`GitHubException`, which extends `MorphirException` and renders its variant and message), and a client that can list
those objects for a repository. Live calls take `Env[TokenProvider]`. Named providers (const, flags, GitHub Actions
`GITHUB_TOKEN`, `gh`, vault) install via Kyo `Layer`. Vault read lives in appkit as `SecretStore`. See [GitHub token
providers and appkit secrets](/design/github-token-providers-and-appkit-secrets.md). It holds no OKF types and no
Morphir IR types.

Each listed issue, pull request, and discussion carries author, createdAt, updatedAt, labels, and comments. createdAt and updatedAt are `Maybe[java.time.Instant]`. GitHub DateTime is an ISO-8601 UTC string; decode uses `Instant.parse`. Discussions also carry upvoteCount, an accepted answer, and nested comment replies. `listDiscussions` takes a `ReplyDepth` (default one level). Listing methods return `ConnectionPage`. Callers page with `after` and positive `PageSize` as `first`; `PageSize.default` is 100. Nested comments are a `ConnectionPage`. `listIssueComments`, `listPullRequestComments`, and `listDiscussionComments` page past the first hundred. `listDiscussionReplies` pages further replies for a comment id from the connection cursor. `getIssue`, `getPullRequest`, and `getDiscussion` look up one object by repository number and return `Maybe` (`Absent` when GitHub returns null). Issue, pull request, and discussion numbers are opaque types (`IssueNumber`, `PullRequestNumber`, `DiscussionNumber`). `GithubNumber` is their union. `IssueOrPullRequestNumber` is the issue and pull request pair. Shared operations such as `toInt` live on the union. `GithubNumber.fold` is overloaded on the member type. `@targetName` gives each overload a distinct JVM bytecode name, because the opaque types erase to `Int`. Cursors are `Cursor`. A discussion comment node id is `DiscussionCommentId`. Public models have `Render` instances. Opaque numbers and ids print as `issue:975`, `pr:3`, `discussion:100`, `cursor:c1`, and `dc:DC_1`. Issue and pull request comments have no upvoteCount. GitHub's IssueComment is not Votable.

Listing methods return `ConnectionPage[A] < (Abort[GitHubException] & Async)`. Recorded JSON decode is pure `Result` lifted into that row. Live HTTP cannot be a bare `Result`.

`kyo-caliban` is a GraphQL server and is out of scope. The client path is still `caliban-client` plus an HTTP backend, against a **subset** of GitHub's schema. REST is used only for endpoints GraphQL lacks. The `gh` CLI is a later sibling module, `morphir/connector/github-cli`, and may be JVM-only.

**Codegen (settled).** Generated client Scala is checked in, produced by the Mill script
`morphir/connector/github/schema/gen-client.scala`, not by a module task. Caliban's codegen plugin is sbt-shaped;
the script is the documented command (`./mill morphir/connector/github/schema/gen-client.scala`). GitHub's subset
schema will change slowly enough that a checked-in file is reviewable. A Mill codegen task can be added later if
regeneration becomes frequent. The subset schema itself is vendored in the module. Caliban's generator API is ZIO;
that stays inside the script. The published module uses `caliban-client` (no ZIO compile dependency) plus `kyo-http`.

**HTTP stack (checked, split).** `kyo-http` 1.0.0-RC7 Scala sources compile on JVM, JS, and Native.

Live POST is wired on the JVM and on Node.js. The github JS module mixes `MorphirJSNodeModule`, which sets
`ModuleKind.CommonJSModule`. Without that, Scala.js `NoModule` cannot import `node:fs` / `node:net` / `node:tls`.
kyo-http's JS backend is Node-only. A browser consumer whose link reaches `GithubClient.live` inherits that
requirement.

**Browsers (settled).** There is no `fetch` floor in kyo-http 1.0.0-RC7, and this module will not add one. A Scala.js
`fetch` transport could POST JSON, but authenticated calls to `api.github.com/graphql` from a page origin fail CORS.
GitHub does not make that a supported client-side pattern. The token would also sit in the page. A web app that needs
live GitHub data goes through a same-origin proxy, not `GithubClient.live`. Electron ([0025](../../../intent/0025-electron-appkit.md))
is a browser-shaped host with Node, so it uses the Node backend already wired. Recorded fixtures and decode stay
usable without posting. Splitting a Node-free JS artifact is later work, only if a page must load this module without
Node.

Scala Native does not take `kyo-http`. Kyo 1.0.0-RC7 fixes the macOS link failure that blocked it at RC6
([kyo#1896](https://github.com/getkyo/kyo/pull/1896)). The epoll and io_uring bindings now call `kyo_*` symbols that
kyo-net defines in its bundled C, and off Linux those return `ENOSYS`. The published
`kyo-net_native0.5_3-1.0.0-RC7` artifact was still generated on a Linux host, so `KqueueBindingsImpl` is still a
throwing stub ("Required header(s) [sys/event.h] not available on this platform."). Kqueue is the only Native backend
that macOS can select, and Native has no fallback below it. A macOS binary should therefore link and then fail
backend selection with `NetBackendUnavailableException`. That outcome comes from reading the kyo source and the jar;
it is unverified, because no build here has linked the connector against `kyo-http` on Native. The link would also
need the system OpenSSL (`MorphirNativeOpenSsl` in `build.mill`). `GithubClient.live` exists on Native and listing
fails with `GitHubException.Transport`.

Recorded GraphQL fixtures run on all three. Tests do not call `api.github.com`. Live listing builds GraphQL
documents from the generated `caliban-client` helpers.

### `morphir/langkit/markdown`

Artifact `org.finos.morphir::morphir-langkit-markdown`. Package `morphir.langkit.markdown`. JVM, JS, and Native. Depends on `langkit.core` for `Span`. A `QueryableTree` instance is later work and depends on `langkit.trees`.

[Intent 0033](../../../intent/0033-markdown-compilation.md) proposes adding two writer artifacts beneath this one, and nothing below has been built yet. `morphir-langkit-markdown` is not renamed: it keeps its coordinate and its package, and gains a `Compiler[Out]` fold algebra beside the CST, the AST, the transformers and the parser. `morphir/langkit/markdown` becomes a published module that is also a parent directory. `morphir/model` already has that shape: it publishes as `morphir-model`, while `morphir/model/compat/v3` publishes as `morphir-model-compat-v3`. Two writers sit under it: `morphir-langkit-markdown-scalatags`, the CommonMark conformance oracle, and `morphir-langkit-markdown-kyo-ui`, the browser path and the only one that takes `kyo-ui`. Their nesting gives `morphir/<family>/<leaf>` from [decision 0013](/decisions/0013-published-library-families.md) its first multi-segment leaves, spelled `markdown-scalatags` and `markdown-kyo-ui`; the coordinate rule `morphir-<family>-<leaf>` is unchanged, and the `kyo/ui` directory split is what produces the hyphen. The stage names follow unified's parser, transformers, compiler pipeline, whose unist tree shape this repository already implements in `morphir.langkit.trees.unist`.

`langkit.core` mixes `MorphirPublishModule` so a published markdown module can depend on it. Mill's `PublishModule` will not take an unpublished `moduleDep`.

**Parser (subset, Morphir-owned).** `commonmark-java` is JVM-only and must not enter this module. The module owns a CommonMark subset parser that compiles on JVM, JS, and Native: ATX headings, paragraphs, fenced code, unordered lists, and thematic breaks. Inlines stay raw text. Nested lists, Setext headings, and a full inline parser are later. A third-party engine remains allowed if one appears on all three platforms.

### `morphir/knowledge/okf`

Artifact `org.finos.morphir::morphir-knowledge-okf`. Package `morphir.knowledge.okf`. JVM, JS, and Native.

The shared sources hold the OKF model (bundle, concept, frontmatter) and depend on `langkit.markdown` for bodies, which [0033](../../../intent/0033-markdown-compilation.md) narrows to `langkit.markdown.core`; okf parses bodies and does not compile them, so it never pulls in `kyo-ui`. `Concept.parse` parses the whole file under an `MdProfile` that recognizes YAML frontmatter and reads the block off the parsed root; it split the leading fence itself at first, and that split now belongs to the parser. Frontmatter accessors are permissive (`Maybe`). `Bundle.parse` loads from in-memory files; the root `index.md` must carry `okf_version`. GitHub ingest depends on `connector.github` and also lives in shared sources, so it follows the connector onto JS and Native. JVM-only pieces, if any appear, go in `jvm/src`.

The library takes `DocKind`, frontmatter split, and the bundle shape from the kb skill (`KbModel` / `KbStore`). Frontmatter decoding uses Kyo `kyo-schema-yaml`, not a handwritten parser or SnakeYAML. Optional fields use `Maybe`. Snake-case OKF keys such as `okf_version` map onto camelCase fields via `@rename`. `-Yretain-trees` is off by default (opt in with `MorphirRetainTrees`) so `Tag[Maybe[A]]` works; see https://github.com/getkyo/kyo/issues/1883. The library does not take commonmark-java. It has its own validation engine, and the check commands of the kb tool use it through `morphir/knowledge/hosting`. The other commands of the tool still have their own loader.

The MicroKanren-style library now lives at `morphir/knowledge/logic` and publishes as
`org.finos.morphir::morphir-knowledge-logic` for JVM and Scala.js. Its Scala package remains
`morphir.knowledge.logic`.

### `morphir/knowledge/hosting`

Artifact `org.finos.morphir::morphir-knowledge-hosting`. Package `morphir.knowledge.hosting`. JVM, JS, and Native. It has the operations on a knowledge base that a host needs, and starts with the checks. A host supplies a `KnowledgeReader` and a `SourceHistory` as Kyo capabilities. The readers over a disk and over git checkouts use `kyo-system`. On Scala.js they need Node, and the reader over memory does not. `RecordProfile` has the rules for decision records and intents. [Decision 0020](/decisions/0020-hosts-share-one-knowledge-hosting-library.md) has the reasons.

### `morphir/appkit`

Artifact `org.finos.morphir::morphir-appkit`. Package `morphir.appkit`. First surface is `SecretStore` plus macOS Keychain and JVM java-keychain backends. Its `SecretException` extends `MorphirException`. `javaKeychain` pins `com.github.javakeyring:java-keyring:1.0.4` as an implementation detail. `macOsKeychain` runs `security find-generic-password` on the JVM, Node, and Scala Native. This is host capability, not a vault kit and not Electron. GitHub's vault `TokenProvider` depends on it. Detail: [GitHub token providers and appkit secrets](/design/github-token-providers-and-appkit-secrets.md). `electron` and `codeium` children wait on [0025](../../../intent/0025-electron-appkit.md) and [0026](../../../intent/0026-codeium-appkit.md).

## Delivery intents

The intent bundle records the work. This note is the narrative they serve.

| Intent | Role |
| --- | --- |
| [0020 GitHub GraphQL connector](../../../intent/0020-github-graphql-connector.md) | The published GitHub client |
| [0021 Markdown langkit](../../../intent/0021-markdown-langkit.md) | Cross-platform markdown CST |
| [0033 Markdown compilation](../../../intent/0033-markdown-compilation.md) | Markdown AST to `kyo.UI`, and the core/compiler split |
| [0022 OKF knowledge library](../../../intent/0022-okf-knowledge-library.md) | OKF model on top of markdown |
| [0023 Import GitHub sources into OKF](../../../intent/0023-import-github-sources-into-okf.md) | Ingest, after 0020 and 0022 exist |
| [0024 GitHub CLI connector](../../../intent/0024-github-cli-connector.md) | `gh` wrapper, may be JVM-only |
| [0025 Electron appkit](../../../intent/0025-electron-appkit.md) | Host-app integration, later |
| [0026 Codeium appkit](../../../intent/0026-codeium-appkit.md) | Host-app integration, later |
| [0027 Stop using contrib for first-class work](../../../intent/0027-stop-using-contrib-for-first-class-work.md) | Deprecation of the parking lot |
| [0028 Remove or absorb morphir/toolkit](../../../intent/0028-remove-or-absorb-morphir-toolkit.md) | Removal of the unwired directory; superseded by 0043 |
| [0042 Deprecate the classic ZIO-based library](../../../intent/0042-deprecate-the-classic-zio-based-morphir-library.md) | Deprecation notice for the classic family |
| [0043 Remove the classic ZIO-based library](../../../intent/0043-remove-the-classic-zio-based-morphir-library.md) | Removal of the classic family, `morphir/toolkit` included |

Intent 0004 (project intent outward as GitHub issues) stays Cancelled. GitHub in this story is a source, not an output.

## Unresolved

1. **Live HTTP on Native.** `kyo-http` 1.0.0-RC7 live POST is wired on the JVM and on Node.js. Scala Native stays stubbed. RC7 removed the macOS link failure, but the published kyo-net Native artifact still carries a throwing kqueue stub, so a macOS binary has no I/O backend (unverified, read from source). Linux Native is untested. A kyo release whose published Native artifact has working kqueue bindings would reopen this. Tracked by [intent 0041](../../../intent/0041-live-github-http-on-scala-native.md).
2. **Markdown parser.** Full CommonMark (inlines, nested lists, Setext headings) and whether a third-party engine replaces the Morphir-owned subset. The subset is the current production parser, not a compile stub.
3. **Markdown output fidelity.** Whether kyo-ui's HTML matches the CommonMark fixtures byte for byte, given how exact they are about whitespace, void-tag spelling and entity escaping. Unverified until the spike in [0033](../../../intent/0033-markdown-compilation.md) runs. A large structural divergence would force a spec-exact writer and defeat the single-output-path design.
4. **Caliban subset workflow.** How the GitHub schema is cut down before codegen (hand-edited SDL, a documents file, or an external subset tool). The first subset is small enough to edit by hand. A tool is not required until the operation set grows.
5. **OKF fidelity.** When the commands of the kb tool that do not check, such as `index` and `refresh`, switch onto the library. `morphir/knowledge/hosting` loads a knowledge base from a disk and checks it.

A finding that Native HTTP is impossible would reopen the platform half of [decision 0013](/decisions/0013-published-library-families.md), as that record already says.
