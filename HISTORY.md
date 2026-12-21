# Version history

| Tag | Date | Version |
|---|---|---|
| `alpha` | 18 Jun 2026 | First complete app: one `app.R` with helpers for CFA, SEM, mediation, latent moderation and invariance |
| `beta` | 18 Jun 2026 | Deployment copy for shinyapps.io |
| `v1.0` | 20 Jun 2026 | SEMpathy v1.0: invariance verdicts, directional correlations, higher-order factors, multi-path moderation |
| `v1.0.1` | 20 Jun 2026 | semPlot optional, so the app runs in the browser (shinylive) |
| `standalone` | 25 Sep 2026 | Dimensionality comparison, Word APA report, replication script, Docker and Hugging Face deployment |
| `v4-start` | 28 Sep 2026 | Rebuilt as an R package (golem) with one file per page |
| `v4-testing-pass` | 14 Dec 2026 | Real Shiny modules, a full test suite, and the fixes from a testing pass |
| `v4-guided` | 21 Dec 2026 | Guidance engine, method log, practice datasets with answer keys, parallel test runner |
| `v4-longitudinal` | 21 Dec 2026 | RI-CLPM, panel networks and DSEM |
| `v4-expert` | 21 Dec 2026 | Reported statistics first, APA formatting, verified references, Method and Results drafts |
| `v4-dsem` | 21 Dec 2026 | DSEM parameters chosen one by one, in conventional notation |
| | 21 Dec 2026 | Hugging Face Spaces deployment (added with `standalone`) removed: the app is run locally or on shinyapps.io |

To look at a version: `git switch --detach v1.0` (back with `git switch main`).
To compare two: `git diff v1.0 standalone -- R/helpers.R`.

History before 21 December 2026 was recreated from saved copies of each version; the steps
between two saved copies are dated by the files' modification times.
