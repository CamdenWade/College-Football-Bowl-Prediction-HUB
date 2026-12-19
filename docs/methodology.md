# Modeling methodology

## Forecast architecture
The project uses expanded ridge logistic probability modeling with 20 baseline inputs and a separately frozen tuned Elo comparison. Baseline feature categories address ratings and record, scoring, recent form, offense, defense and venue/context.
Team orientation is fixed across the forecast and benchmark. Feature contrasts are descriptive inputs, not causal effects or feature importance.

## Model selection
The 40-predictor advanced efficiency research candidate was not promoted. The historical models were compared on matched observations; lower probability loss, calibration and parsimony informed the decision.
The comparison was descriptive retrospective research on a previously used development sample, not an untouched holdout or live postseason performance.

## Playoff methodology
The hybrid path uses production ridge for the four confirmed first-round games and frozen neutral-site Elo for later possible matchups. The alternative uses frozen Elo throughout.
A displayed matchup-specific probability is conditional on those teams meeting; exact advancement and event-win probabilities account for all feasible paths. Archived simulation summaries are displayed rather than rerun.

## Contest framework
There are 31 fixed confidence assignments, each point value from 1 through 31 used once (496 total). Later-round conditional selections use unconditional event-win probabilities for ranking; the championship tiebreaker is a heuristic.
