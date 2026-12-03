# Spec Delta

## ADDED Requirements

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
