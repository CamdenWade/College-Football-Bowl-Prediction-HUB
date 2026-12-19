# College Football Bowl Prediction HUB

An independent R and Shiny sports analytics portfolio project by Camden Wade, focused on predicting the 2026-27 college football postseason.
**[View the deployed dashboard](https://camden-wade.shinyapps.io/college-football-bowl-prediction-hub/)**

## Project overview
- 37 frozen confirmed-matchup win-probability forecasts and a separately archived tuned Elo benchmark.
- Expanded ridge probability model with 20 baseline predictors; advanced efficiency-feature research remains a descriptive retrospective comparison, not a promoted production model.
- A 12-team playoff framework with two archived bracket paths, exact advancement probabilities and archived Monte Carlo summaries.
- A 31-pick fixed confidence entry totaling 496 assigned points, distinct from a verified external contest submission.
- Prospective evaluation rules designed to preserve original predictions and evaluate only verified, eligible outcomes.

## Dashboard
| View | Purpose |
| --- | --- |
| Overview | Prediction coverage and selected forecast summaries |
| Bowl Predictions | Filter and compare archived ridge and Elo probabilities |
| Matchup Explorer | Compare probabilities and inspect baseline inputs |
| CFP Bracket & Simulation | Archived bracket paths and advancement distributions |
| Contest Tracker | Frozen confidence selections and pending outcomes |
| Prediction Performance | Prospective evaluation cohorts and eligibility |
| Model Development | Historical comparison and calibration |
| Methodology & Integrity | Release history, scope and evaluation rules |

## Repository scope
**This is a source-review repository, not a standalone runnable checkout.** It contains the four original Shiny implementation files and project documentation. The 36-table RDS snapshot and its manifest are deliberately not included.
No raw or normalized provider datasets, credentials, trained models, private result ledgers or internal audit evidence are redistributed here. The full acquisition and training pipeline is outside this publication scope.
The source is preserved without alterations. Local execution requires the exact separately maintained and authorized snapshot. A fresh clone alone cannot start the original app; no placeholder data or postgame substitutions are supplied.
The deployed app shows the initial unscored forecast snapshot, not a live result service. Prior local QA and selected operator-attested live checks passed within their documented scope; a remote automated renderer timeout remains unresolved.

## Historical release record
- [Initial forecast release (v0.1.0)](https://github.com/CamdenWade/College-Football-Bowl-Prediction-HUB/releases/tag/v0.1.0-initial-forecasts)
- [Fixed contest bracket release (v0.2.0)](https://github.com/CamdenWade/College-Football-Bowl-Prediction-HUB/releases/tag/v0.2.0-contest-bracket)
These links identify previously published artifacts for provenance. They are not new data distributions or a declaration of redistribution rights. The prior releases remain unchanged.

## Technical documentation
- [Modeling methodology](docs/methodology.md)
- [Snapshot schema overview](docs/data_dictionary.md)
- [Reproducibility and QA](docs/reproducibility.md)
- [Evaluation protocol](docs/evaluation_protocol.md)
- [Limitations](docs/limitations.md)
- [Data-source attribution and rights](docs/attribution-and-rights.md)
- [Copyright and third-party rights](COPYRIGHT.md)

This is an independent academic/portfolio analytics demonstration, not an official NCAA, CFP, ESPN, provider or contest product. Predictions are uncertain.
