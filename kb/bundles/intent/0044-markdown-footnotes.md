---
type: Intent
title: Markdown footnotes
description: "Recognize GitHub-style footnotes behind an opt-in extension, and render them as cmark-gfm does."
state: Released
kind: feature
breaking: true
created: 2026-12-01
state_since: 2026-12-04
tags: [langkit, markdown, footnotes, okf]
sources:
  - id: okf-0-3-support
    resource: "OpenSpec change okf-0-3-support in finos/morphir-scala (proposal, design and the markdown-footnotes spec)"
    title: OpenSpec change okf-0-3-support
  - id: cmark-gfm-extensions
    resource: https://github.com/github/cmark-gfm/blob/63dd7b72e0b785a967cb2f760e22e4e5e45bcd4b/test/extensions.txt
    title: cmark-gfm test/extensions.txt, the footnote examples
  - id: okf-spec
    resource: https://github.com/open-knowledge-format/open-knowledge-format/blob/527e81aff55992be21507e97004286789126f88c/SPEC.md
    title: Open Knowledge Format specification, version 0.3, sections 4.2 and 5.1
capability: morphir/morphir-scala:/markdown-gfm-profile.md
artifacts: [pkg:maven/org.finos.morphir/morphir-langkit-markdown_3@0.5.0-M14, pkg:maven/org.finos.morphir/morphir-langkit-markdown_sjs1_3@0.5.0-M14, pkg:maven/org.finos.morphir/morphir-langkit-markdown_native0.5_3@0.5.0-M14]
---

# 0044 — Markdown footnotes

Recognize GitHub-style footnotes behind an opt-in extension, and render them as cmark-gfm does.

A footnote has two parts. `[^q3]` in running text is the reference. A line that starts with `[^q3]:` is the
definition, and it holds the note. `morphir-langkit-markdown` will read both into its syntax trees, write them back
unchanged, and render them to HTML with numbers and back links.

## Problem

`morphir-langkit-markdown` has no footnote support. It reads `[^q3]` as literal text.
[0035](/0035-github-flavored-markdown-profile.md) added the five extensions that the GitHub Flavored Markdown (GFM)
specification defines, and footnotes are not one of them.

The Open Knowledge Format (OKF), which this knowledge base follows, now needs them. Version 0.3 defines a concept body
as CommonMark with GFM tables and footnotes.[^okf-spec] It also uses a footnote to cite the source of one claim: the
footnote's label is the `id` of an entry in the concept's `sources`. `morphir-knowledge-okf`
([0022](/0022-okf-knowledge-library.md)) reads concept bodies through this parser. Without footnotes, it cannot tell
which source supports which claim.

## Approach

### An opt-in extension

`MdExtension.Footnotes` joins the set of extensions that a profile enables. `MdProfile.gfm` does not enable it, because
the GFM specification does not define footnotes. A caller that wants what GitHub shows asks for both. A document parsed
without the extension gives the same tree as before.

### Where the parser decides

The placement follows
[decision 0015](../morphir/morphir-scala/decisions/0015-profile-branches-at-the-earliest-capable-stage.md): branch at
the earliest stage whose output tree can record the decision.

- Block parsing recognizes a definition. A definition is a container, like a list item, so it can hold paragraphs,
  quotes and code blocks.
- Inline parsing recognizes a reference, because only that stage has the set of definitions. `[^label]` with no matching
  definition stays text.

An inline link or a reference link of any form wins over a footnote reference. `[^note](/target)` is a link. This is the
order that cmark-gfm uses.

### Trees and writers

A definition stays in the tree where the author wrote it, so the Markdown writer can put it back there. A reference
keeps its label as written, and also carries the label of its definition, because the two can differ in case.

Numbers depend on the whole document. The fold that drives every writer computes them in one pass and gives each writer
plain values. The HTML writer and the kyo-ui writer then cannot number the same document differently.

This makes the change a source break. The `Compiler` algebra gains abstract methods, so a writer outside this
repository must add them.

### Conformance

No specification defines footnotes, so the reference is GitHub's own implementation. Its test file has three footnote
examples.[^cmark-gfm-extensions] The conformance suite will run them byte for byte, with a recorded baseline of 3 of 3.
Three examples are a weak measure, so unit tests cover the other cases, such as an empty definition and a definition
inside a list.

The full requirements and the design are in the OpenSpec change that delivers this work.[^okf-0-3-support]

## Where this stands

Released on 2026-12-04 in 0.5.0-M14, for the JVM, Scala.js and Scala Native. The ScalaTags and kyo-ui writers of the same
release render footnotes. The [Markdown GFM Profile Capability](../morphir/morphir-scala/markdown-gfm-profile.md) describes
what the extension does today.

## Rejected alternatives

| Alternative | Why it was rejected |
| --- | --- |
| Enable footnotes in `MdProfile.gfm` | The profile would no longer match the specification it is measured against, and existing callers would get different trees. |
| Keep definitions in a field on the document root | A definition can occur anywhere, so a field loses its position and the Markdown writer cannot restore it. |
| Store the numbers on the tree nodes | Any later edit of the tree makes the numbers wrong. |
| Support inline footnotes, `^[text]` | Pandoc defines that form. cmark-gfm does not support it, and OKF names only `[^label]`. |

## Unresolved

The other features that GitHub shows but the GFM specification does not define stay open in
[0035](/0035-github-flavored-markdown-profile.md). Examples are alerts and math.

A published footnote specification would change the conformance reference. Until then, a later cmark-gfm release can
change its output, and the vendored commit must then move together with the baseline.

[^okf-spec]: Open Knowledge Format specification, version 0.3, sections 4.2 and 5.1
[^cmark-gfm-extensions]: cmark-gfm test/extensions.txt, the footnote examples
[^okf-0-3-support]: OpenSpec change okf-0-3-support
