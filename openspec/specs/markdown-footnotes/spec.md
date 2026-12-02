# markdown-footnotes Specification

## Purpose

Defines footnotes in `morphir-langkit-markdown`: how a profile turns them on, how footnote definitions and references
are recognized, how the trees represent them, and how the writers render them. No specification defines footnotes,
so the reference is cmark-gfm, GitHub's implementation, through the footnote examples in its `test/extensions.txt`.

Running example, with footnotes enabled:

```markdown
Revenue grew[^q3]. See also[^nope].

[^q3]: Quarterly report, page 4.
[^unused]: Never referenced.
```

`[^q3]` is a reference, because a definition matches it. `[^nope]` stays literal text. The HTML writer numbers `q3` as
1, adds one section of footnotes at the end with a back link to the reference, and leaves out `unused`. The Markdown
writer writes both definitions back where they were.

## Requirements

### Requirement: Footnotes are an opt-in extension
The system SHALL recognize footnotes only when the parse profile enables the footnotes extension. The GFM profile
SHALL NOT enable it. Without it, a document SHALL parse exactly as it does with no footnote support.

#### Scenario: Extension off
- **WHEN** the running example is parsed with the CommonMark profile
- **THEN** the result equals the parse of the same text by the current release, with no footnote nodes

#### Scenario: GFM profile
- **WHEN** a caller reads the extensions of the GFM profile
- **THEN** they are tables, task list items, strikethrough, autolinks and tag filter, and not footnotes

### Requirement: Recognize footnote definitions
With footnotes enabled, a line that starts with `[^label]:`, with up to three spaces of indentation, SHALL open a
footnote definition. The text after the colon and each following line indented four or more columns SHALL be the
definition's content, parsed as block content.

#### Scenario: One-line definition
- **WHEN** a document contains `[^q3]: Quarterly report, page 4.`
- **THEN** it has a footnote definition with label `q3` that holds one paragraph

#### Scenario: Multi-block definition
- **WHEN** a definition line is followed by a line indented four columns that holds `> quoted`, then a blank line,
  then a line indented four columns that holds text
- **THEN** the definition holds a block quote and then a paragraph

#### Scenario: Indented code inside a definition
- **WHEN** the line after `[^n]:` is indented eight columns
- **THEN** the definition holds an indented code block

### Requirement: Resolve footnote references against definitions
With footnotes enabled, `[^label]` in inline content SHALL be a footnote reference when the document has a definition
with a matching label, before or after it. Otherwise it SHALL stay literal text. Labels SHALL match as link labels do:
case-insensitively, with whitespace collapsed.

#### Scenario: Definition after the reference
- **WHEN** `[^q3]` occurs in a paragraph and `[^q3]:` is defined later in the document
- **THEN** the paragraph holds a footnote reference with label `q3`

#### Scenario: No definition
- **WHEN** `[^nope]` occurs and no definition has the label `nope`
- **THEN** the paragraph holds the text `[^nope]`

#### Scenario: Case-insensitive match
- **WHEN** `[^Note]` occurs and the definition is `[^note]:`
- **THEN** the reference resolves to that definition, keeps `Note` as written, and carries `note` as the definition's
  label

### Requirement: Links take precedence over footnote references
The system SHALL try an inline link, then a reference link in its full, collapsed or shortcut form, before it reads
`[^label]` as a footnote reference. This is cmark-gfm's order.

#### Scenario: Inline link with a caret label
- **WHEN** a paragraph holds `[^note](/target)` and the document defines `[^note]:`
- **THEN** the paragraph holds a link to `/target` with text `^note`, and no footnote reference

#### Scenario: Reference link with a caret label
- **WHEN** a paragraph holds `[^note][ref]`, the document defines `[ref]: /x` and `[^note]:`
- **THEN** the paragraph holds a link to `/x`, and no footnote reference

#### Scenario: Shortcut reference link with a caret label
- **WHEN** a document holds `[^a]`, the link definition `[^a ]: /x` and the footnote definition `[^a]: note`
- **THEN** `[^a]` is a link to `/x`, and no footnote reference

### Requirement: Represent footnotes in both trees
The AST SHALL hold a footnote definition as flow content in its source position, with its label and children, and a
footnote reference as phrasing content with its label as written and its definition's label. The CST SHALL hold both with source spans. The tree query
module SHALL expose both node kinds.

#### Scenario: Definition stays in place
- **WHEN** a definition sits between two paragraphs
- **THEN** the AST root's children are the paragraph, the definition and the paragraph, in that order

#### Scenario: Query by kind
- **WHEN** a tree query asks for footnote references in a parsed document
- **THEN** it returns each reference node with its label

### Requirement: Round-trip footnote source
The concrete syntax tree SHALL print a document that contains footnotes back to the exact input text, and its nodes
SHALL tile the input. The Markdown writer SHALL write each definition and reference so that the written text, when
parsed again, gives an equal AST.

#### Scenario: CST round-trip
- **WHEN** the running example is parsed to a CST and printed
- **THEN** the printed text equals the input byte for byte, and no tiling error is reported

#### Scenario: Writer round-trip
- **WHEN** the AST of the running example is written to Markdown and the result is parsed
- **THEN** the new AST equals the original AST without source positions

### Requirement: Render footnotes as cmark-gfm does
The HTML writer SHALL number references in order of first use, give each reference a back link from its definition,
render one footnotes section after the body that lists only referenced definitions in number order, and href-escape
labels in every `id` and `href`.

#### Scenario: Numbering and unused definitions
- **WHEN** the running example is rendered to HTML
- **THEN** `[^q3]` renders as a superscript link numbered 1 to `#fn-q3`, and the section lists `q3` and not `unused`

#### Scenario: Repeated reference
- **WHEN** one label is referenced three times
- **THEN** the references get ids `fnref-<label>`, `fnref-<label>-2` and `fnref-<label>-3`, all show number 1, and
  the definition has three back links

#### Scenario: Unsafe label
- **WHEN** a label contains `"><script>`
- **THEN** every `id` and `href` that holds the label percent-encodes it, and no raw `<script>` element is written

#### Scenario: Reference spelled differently from its definition
- **WHEN** `[^Note]` refers to the definition `[^note]:`
- **THEN** the reference's `id`, its `href` and the back link all use `note`, the definition's spelling

### Requirement: Render footnotes in the kyo-ui writer
The kyo-ui writer SHALL render the same structure as the HTML writer: numbered references, one footnotes section after
the body, and back links.

#### Scenario: kyo-ui structure
- **WHEN** the running example is compiled with the kyo-ui writer
- **THEN** the output has one reference numbered 1 and one footnotes section that holds one item

### Requirement: Measure footnotes against cmark-gfm
The conformance suite SHALL run the footnote examples of the vendored cmark-gfm `test/extensions.txt` under a profile
with footnotes enabled. A recorded baseline SHALL fail the suite when the score drops below it.

#### Scenario: Baseline
- **WHEN** the conformance suite runs
- **THEN** the footnote fixtures report 3 of 3 passing, and the result is checked against the recorded baseline
