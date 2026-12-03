# okf-traversal Specification

## Purpose

Defines how the OKF library addresses and walks a set of OKF bundles. It covers document keys, link extraction,
classification and resolution, the link graph, orphans, related documents and supersession chains. The behavior
matches moonrockz/mission-control's OKF relationships and queries capabilities.

Running example: bundle `acme` holds `index.md` (links to `orders.md`), `orders.md` (links to `customers.md` and
`/missing.md`), `customers.md`, `notes.md` (no links in or out), and `old.md` (`status: deprecated`,
`superseded_by: orders.md`). Bundle `shared` holds `glossary.md`, which `customers.md` links to as
`../shared/glossary.md`. The bundles' roots in the store are `kb/acme` and `kb/shared`.

## Requirements

### Requirement: Address documents by bundle and path
The system SHALL hold a set of bundles, each with a unique label and a root directory in one shared store, plus stray
Markdown files outside every bundle. It SHALL address each document by a key of bundle label and bundle path, and
SHALL find a bundle by label or by a store path inside it.

#### Scenario: Lookup by key
- **WHEN** a caller looks up the key `acme` and `/orders.md`
- **THEN** the result is the concept `orders.md` of bundle `acme`

#### Scenario: Duplicate label
- **WHEN** a caller builds the set with two bundles labelled `acme`
- **THEN** construction fails with an error that names the label

### Requirement: Extract links with lines
The system SHALL extract each link of a document body (inline, reference-style and autolink) with its text, its
destination and its line in the file, and SHALL ignore images and text inside code.

#### Scenario: Line includes frontmatter
- **WHEN** `orders.md` has 4 frontmatter lines and its first link is on body line 3
- **THEN** that link's line is 7

#### Scenario: Link in code
- **WHEN** a body has `[x](y.md)` inside a code span
- **THEN** no link is extracted

### Requirement: Classify and resolve link destinations
The system SHALL classify a destination as external (it has a URI scheme), anchor (it starts with `#`),
bundle-rooted (it starts with `/`) or relative. It SHALL resolve a non-external destination after it removes the
fragment and query and percent-decodes the path. A bundle-rooted destination resolves from the bundle root, and a
relative one from the directory of its file.

#### Scenario: Relative destination
- **WHEN** `guides/a.md` links to `../orders.md#totals`
- **THEN** the target is `/orders.md`

#### Scenario: Percent-encoded destination
- **WHEN** a link destination is `/my%20notes.md`
- **THEN** the target is `/my notes.md`

### Requirement: Keep escapes visible
The system SHALL mark a destination that resolves above its bundle root as escaping, SHALL NOT move it back into the
bundle, and SHALL resolve it against the other bundles of the set when one holds the target.

#### Scenario: Cross-bundle link
- **WHEN** the running example graph is built
- **THEN** `customers.md` has an outbound edge to `glossary.md` of bundle `shared`, and the edge is marked escaping

### Requirement: Build the link graph
The system SHALL build a directed graph of body links, OKF path fields and profile relations. Each edge SHALL record
its source key, its kind, its line when it has one, its target, and how a path field resolved. A path field (`resource`,
`sources[].resource`, `superseded_by`) SHALL give an edge only when it resolves to a concept of the same bundle, as OKF
§6.4 says. It SHALL never give an edge to an index, a log or another bundle.

#### Scenario: Outbound and backlinks
- **WHEN** the running example graph is built
- **THEN** `orders.md` has outbound edges to `customers.md` and `/missing.md`, and `orders.md` has backlinks from
  `index.md` and from `old.md`'s `superseded_by`

#### Scenario: Path field to a reserved document
- **WHEN** a concept has `superseded_by: /index.md`
- **THEN** the graph has no path-field edge from that concept

#### Scenario: Root fallback edge
- **WHEN** a bundle declares `okf_version: "0.2"`, `guides/a.md` has `superseded_by: metrics/new.md`, and only the
  concept `/metrics/new.md` exists
- **THEN** the graph has a path-field edge from `guides/a.md` to `/metrics/new.md`, marked as a root fallback

### Requirement: Keep broken links in the graph
The system SHALL keep an edge whose target does not resolve as a broken edge, and SHALL list broken edges and the
documents that link to a given missing path.

#### Scenario: Broken target
- **WHEN** the running example graph is built
- **THEN** the broken edges are exactly the one from `orders.md` to `/missing.md`

### Requirement: Report orphans
The system SHALL report each concept with no backlink from another document as an orphan. A link from a concept to
itself SHALL NOT count. The caller SHALL choose whether links from index documents count as backlinks.

#### Scenario: Self-link only
- **WHEN** `self.md` links only to itself and no other document links to it
- **THEN** `self.md` is an orphan

#### Scenario: Orphans with index links counted
- **WHEN** a caller asks for orphans of the running example and counts index links
- **THEN** the orphans are `notes.md` and `old.md`

#### Scenario: Orphans without index links
- **WHEN** a caller asks for orphans and does not count index links
- **THEN** `orders.md` is not an orphan, because `old.md` links to it

### Requirement: Walk related documents
The system SHALL return a start set plus each document that the graph connects to it in a chosen direction (outgoing,
incoming or both) within a depth of 1 or more. The walk SHALL cross bundles and SHALL add an index or log document
without following its links. It SHALL NOT add broken, external, anchor or non-document targets.

#### Scenario: Depth 1 outgoing
- **WHEN** a caller walks from `orders.md` with depth 1, outgoing
- **THEN** the result is `orders.md` and `customers.md`

#### Scenario: Depth 2 outgoing crosses bundles
- **WHEN** a caller walks from `orders.md` with depth 2, outgoing
- **THEN** the result also holds `glossary.md` of bundle `shared`

#### Scenario: Depth 0
- **WHEN** a caller asks for depth 0
- **THEN** the depth value cannot be built, and the error says that the depth is 1 or more

### Requirement: Follow supersession chains
The system SHALL resolve the replacement of a concept with `status: deprecated` through `superseded_by`, follow the
chain to its end, and stop without looping when the chain has a cycle, reporting the cycle. For a concept that is not
deprecated, the lookup SHALL report that it has no actionable supersession, even when `superseded_by` is set.

#### Scenario: Not deprecated
- **WHEN** a concept has `status: stable` and `superseded_by: /orders.md`
- **THEN** the lookup reports no actionable supersession

#### Scenario: Direct replacement
- **WHEN** a caller asks for the current replacement of `old.md`
- **THEN** the result is `orders.md`

#### Scenario: Cycle
- **WHEN** `a.md` and `b.md` are deprecated, `a.md` is superseded by `b.md`, and `b.md` by `a.md`
- **THEN** the lookup ends and reports a cycle through `a.md` and `b.md`

### Requirement: Know other paths of the store
A caller SHALL be able to name files and directories of the store that belong to no bundle. A link to one of them SHALL
NOT be broken, and the named paths SHALL NOT add documents, concepts or strays to the set. Without such paths, a link to
a path outside the bundles SHALL stay broken, as before.

#### Scenario: Link to a repository file
- **WHEN** `orders.md` of the bundle at `kb/acme` links to `../../AGENTS.md`, and the caller names the file `AGENTS.md`
- **THEN** the edge is not broken, and it is marked escaping

#### Scenario: Link to a directory outside the bundles
- **WHEN** `orders.md` links to `../../docs/`, and the caller names the directory `docs`
- **THEN** the edge is not broken

#### Scenario: Path that the caller does not name
- **WHEN** `orders.md` links to `../../MISSING.md`, and the caller names only `AGENTS.md`
- **THEN** the edge is broken

### Requirement: Give the place of a document in the store
A set of bundles SHALL give the path in the store of a document, from its bundle and its path in the bundle. It SHALL give
none for a bundle that is not in the set.

#### Scenario: Document of a bundle
- **WHEN** the bundle `acme` is at `kb/acme`
- **THEN** the path of `acme:/tables/orders.md` is `kb/acme/tables/orders.md`
