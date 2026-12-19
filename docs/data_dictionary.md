# Snapshot schema overview

The accepted private snapshot contract describes 36 tables, including nine empty outcome and scoring schemas. No snapshot files, field values, game rows or serialized table contents are included in this repository.
The original source includes the precise table names, record-count contract and loader checks. This page describes analytical categories, not a provider dataset or redistribution package.

| Category | Purpose |
| --- | --- |
| Forecast and Elo benchmark | Frozen matchup probabilities in a common team orientation |
| Event and conditional registry | Context, scope and later-round event structure |
| Baseline matchup inputs | Pre-release model feature contrasts |
| Playoff bracket and advancement | Archived coherent paths and exact marginal probabilities |
| Contest selections | Fixed pick and confidence assignments |
| Model research | Retrospective aggregate comparison and calibration |
| Evaluation and release policy | Eligibility rules and source-version context |
| Result and scoring schemas | Empty in the initial snapshot; pending is not zero performance |

Probabilities are represented as proportions and displayed as percentages. The loader validates manifest and file hashes before decoding any authorized RDS payload. Do not substitute arbitrary or untrusted RDS files.
