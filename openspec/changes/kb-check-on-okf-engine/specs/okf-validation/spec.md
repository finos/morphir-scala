# Spec Delta

## ADDED Requirements

### Requirement: Report duplicate frontmatter keys
The advisory rule set SHALL hold `frontmatter-duplicate-key`, a warning. It SHALL report each key that a frontmatter
mapping of a readable document has more than one time, at any level. The finding SHALL name the key, and for a top-level
key it SHALL have the line of the last one, whose value counts. Nothing else about how the document is read SHALL change.

#### Scenario: Title given twice
- **WHEN** a concept has `title: A` on line 3 and `title: B` on line 5
- **THEN** the advisory rule set reports one `frontmatter-duplicate-key` warning for `title` on line 5, and the title of
  the concept is `B`

#### Scenario: Duplicate in a source
- **WHEN** an entry of `sources` has the key `resource` twice
- **THEN** the advisory rule set reports one `frontmatter-duplicate-key` warning that names `resource`

#### Scenario: Same key in two entries
- **WHEN** two entries of `sources` each have one `resource`
- **THEN** no `frontmatter-duplicate-key` finding is reported

### Requirement: Give the profiles of a plan
A rule plan SHALL give the profiles that its layers contribute, so that a caller can load bundles and build a graph as the
validation with that plan does.

#### Scenario: Profile of a bundle layer
- **WHEN** the policy layer has the profile `a`, and the layer of the bundle `acme` has the profile `b`
- **THEN** the plan gives `a` and `b`
