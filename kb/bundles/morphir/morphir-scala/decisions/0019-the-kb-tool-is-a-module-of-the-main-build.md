---
type: Decision Record
title: The kb tool is a module of the main build
description: "The sources of the kb command are the Mill module `tools.kb`, so the tool can use the knowledge libraries of this repository; the launcher stays in the kb skill."
state: Accepted
decided: 2026-12-02
tags: [kb, intent, mill, tooling]
status: stable
supersedes: ["0002"]
---

# The kb tool is a module of the main build

The sources of the `kb` command moved from `.claude/skills/kb` to `tools/kb`, as the module `tools.kb` of the main
build. The launcher stayed at `.claude/skills/kb/kb`, so each document, permission rule and CI step that names it stayed
correct. The intent commands stayed in the same tool.

## Summary

The repository had two checkers for the Open Knowledge Format (OKF): the published library `morphir-knowledge-okf`, and
the `kb` command with its own copy of the rules. The two disagreed, and each OKF revision had to be applied two times. To
have one checker, the tool must use the library, and a Mill script cannot do that.

| Option | Outcome | Why |
| --- | --- | --- |
| A module of the main build | Chosen | A change to a rule and its effect on `kb/` are in one pull request |
| The published library as a dependency of the scripts | Rejected | Each rule change would need a release first |
| The sources of the library compiled into the script workspace | Rejected | It copies the dependency lists of four modules into script headers |

## Why

[Decision 0002](/decisions/0002-intent-tooling-lives-in-the-kb-skill.md) put the intent commands in the kb skill because
a Mill script can depend only on files in its own directory. The same limit applied to a library: `moduleDeps` in a
script header failed with `Cannot resolve external module` for a module of the main build. This was tested with Mill
1.2.0-RC1.

The tool had also grown to more than 5,000 lines. The root guidance says that work with logic belongs in the build, and
that a script is for thin launchers.

The intent commands still belong in the tool, because intents and decisions are records of the same knowledge base. Only
the place and the reason changed.

## Consequences

CI now tests the validation library against a real knowledge base of more than 200 documents.

A library or a build file that does not compile also stops `kb`. The knowledge base is plain Markdown, so an author can
still read and edit it, and needs `kb` only when the branch must be green. The `squire` scripts stayed independent,
because they repair the environment in which the main build runs.

A relative path in an option, such as `--out`, now starts at the root of the repository. It started at the skill
directory.

## Revisit when

A script can depend on a module of a build, or the tool must work in a repository that does not have this build.
