# Fixtures of the OKF library

| Path | What it is |
| --- | --- |
| `okf-samples/acme_retail`, `okf-samples/crypto_bitcoin`, `okf-samples/ga4`, `okf-samples/stackoverflow` | The OKF v0.3 sample bundles of [open-knowledge-format/open-knowledge-format](https://github.com/open-knowledge-format/open-knowledge-format), from `bundles/` at commit `527e81aff55992be21507e97004286789126f88c`, without the generated `viz.html` files |
| `okf-samples/LICENSE.md` | The license of those bundles, Apache-2.0, from the same commit |
| `advisory-findings.txt` | Ours: what `RuleSets.advisory` reports on the four bundles at `2026-10-23T00:00:00Z` |

Each file in `okf-samples/` is byte-identical to the one that upstream publishes. Do not edit one. moonrockz/mission-control
tests against the same commit, so the two implementations read the same input.

`SampleBundleTests` fails when the findings are not the recorded ones, and prints the new text. Read the difference
before you record it: each line is something that a user of these bundles starts or stops to see.
