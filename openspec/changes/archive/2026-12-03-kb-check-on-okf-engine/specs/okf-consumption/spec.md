# Spec Delta

## ADDED Requirements

### Requirement: Give the text of any frontmatter key as written
A concept SHALL give the texts of a frontmatter key by name, whether OKF defines the key or not: one text for a scalar,
and one for each scalar of a list. Each text SHALL be what the author wrote, without quotes and without a type
conversion. A null value, an empty text and an absent key SHALL give no text.

#### Scenario: Unquoted date
- **WHEN** a concept has `created: 2026-07-28`
- **THEN** the key `created` gives the one text `2026-07-28`

#### Scenario: List of numbers
- **WHEN** a concept has `supersedes: [0002, 3]`
- **THEN** the key `supersedes` gives the texts `0002` and `3`

#### Scenario: Absent key
- **WHEN** a concept has no key `reason`
- **THEN** the key `reason` gives no text
