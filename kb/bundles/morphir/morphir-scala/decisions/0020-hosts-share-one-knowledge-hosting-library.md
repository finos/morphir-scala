---
type: Decision Record
title: Hosts share one knowledge hosting library
description: "The operations on a knowledge base are in the published library morphir-knowledge-hosting, and each host supplies its access to files and repositories as Kyo capabilities."
state: Accepted
decided: 2026-12-02
tags: [kb, knowledge, kyo, libraries]
status: stable
---

# Hosts share one knowledge hosting library

The operations on a knowledge base went into a published library, `morphir-knowledge-hosting`, and not into the `kb`
command. A host is a program that lets somebody work with a knowledge base: the `kb` command, the Rust CLI in
`finos/morphir`, a desktop, a server or an agent process. The checks were the first operation.

## Summary

| Layer | Has | Does not have |
| --- | --- | --- |
| `morphir/knowledge/okf` | OKF documents, links, rules, and registers as data | Effects, and the conventions of a repository |
| `morphir/knowledge/hosting` | Operations, capabilities, and the rules for decisions and intents | Options, text output and exit codes |
| `tools/kb` | Options, output, and the house rules of this repository | The loader and the rules of the registers |

```mermaid
flowchart LR
    kb["kb command"] -->|plan| hosting["hosting: checks"]
    desktop["another host"] -->|plan| hosting
    hosting -->|documents and rules| okf["okf: validation"]
    hosting -->|asks for files| reader["KnowledgeReader: disk, memory, editor"]
    hosting -->|asks for commits| history["SourceHistory: git, none"]
```

**Figure 1:** A host gives a plan and two capabilities, and gets a report.

## Why

The move of `kb check` onto the validation engine needed a new loader, a new way to ask about files outside the bundles,
and new code for the rules of the two registers. A second host would need exactly the same code. It was cheapest to put it
in the correct place when it was written.

A capability is a trait whose methods return Kyo effects, with `Env` to ask for it and `Layer` to supply it. `SecretStore`
in `morphir/appkit` and `TokenProvider` in `morphir/connector/github` already had this form. An editor can supply a reader
that puts unsaved texts over those on disk. A browser can supply one without a filesystem.

The check asks only for a reader. A capability that can write will be a different type, so a check cannot write by
accident.

## Alternatives rejected

### Keep the operations in the tool and move them later

This was the smallest change. The second host would then pay for the move, and until that day the checks would depend on
the disk and on the output format of one command.

### Put the operations in the OKF library

Each user of `morphir-knowledge-okf` would then get `kyo-system`, and the conventions of the two registers of this
repository.

### Define a Kyo effect

An effect of our own would make the types shorter. It needs a handler for each host, and a plain trait is easier to
implement and to expose over a protocol.

## Consequences

The rules for decisions and intents are an optional profile of the library, so another repository can use them. The house
rules of this repository, such as figure captions, stayed in the tool.

Edits of a knowledge base, and a JSON-RPC process for hosts outside Scala, were left for later changes. The process comes
with its first consumer, because a protocol without one would be a guess.

## Revisit when

The first host outside this repository needs a form that a trait with Kyo effects cannot have.
