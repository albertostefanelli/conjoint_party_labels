# Omission effect: scripts for the tests of Hypotheses 1 to 4

Run from the project root, in this order:

1. `Rscript --vanilla script/omission_effect/01_prepare_data.R`
2. `Rscript --vanilla script/omission_effect/02_tests.R`
3. `Rscript --vanilla script/omission_effect/03_theory_figure.R paper` (independent of the others)

Scripts 1 and 2 use base R only. Script 3 needs `grid`, `here` and `ragg`.

## What each script does

- `01_prepare_data.R` reads `data/green_costs/final/merged.rds`, checks the raw variables
  (stops if a check fails), and builds the policy difference, the valence difference, the kind of
  contest, identical positions, the imagined party gap in three versions, the gap groups and the
  lean. It saves `output/omission_effect/prepared.rds`.
- `02_tests.R` reads `prepared.rds`, fits the logit models, and computes every test of
  Hypotheses 1 to 4 for six variants. It writes `output/omission_effect/tests.csv` and prints the
  main variant.
- `03_theory_figure.R` draws the theory tree of the omission effect and writes
  `output/figures/omission_effect_theory_paper.png`.

## Output files

- `prepared.rds`: a list with `contests` (one row per second-wave contest, 60,336 rows),
  `persons` (one row per respondent, 2,514 rows) and `notes` (one line per column).
  `gap` is the main gap: correlations from first-wave respondents who are not in the second wave,
  with the Scottish National Party and Plaid Cymru from the second-wave leave-one-out
  correlations. `gap_loo` is the leave-one-out gap within the second wave. `gap_wave1_zero` uses
  the first-wave correlations with the two small parties set to zero. The `gap_group*` columns
  hold "low", "middle" or "large" (NA for identical positions and different-party contests).
- `tests.csv`: one row per reported quantity. Columns: `variant`, `test`, `quantity`,
  `estimate`, `se`, `lo`, `hi` (95% interval), `p` (two-sided, no multiplicity correction),
  `n_tasks` (contests, summed over the models that enter), `n_persons` (respondents in any of
  those models), `predicted` (the relation that the hypothesis predicts). The rows with
  `test` = "cells" give the policy weight, the valence weight and 10 times their ratio in each
  kind of contest by gap group and in all contests with different positions.

## Variants in `tests.csv`

`main` (main gap, contests with different positions, pooled quartiles, no controls);
`loo` (leave-one-out gap); `wave1_zero` (first-wave gap, small parties zero); `controls` (screen
side, Germany and climate-item dummies added); `all` (identical-position contests added to the
models that are not restricted to a gap group or a clue direction); `within` (gap quartiles
computed within each kind of contest).

## Tests

Ratios of policy to valence are reported with policy per ten rating points.

| Test in the paper | Equation tag | `test` in `tests.csv` | Main quantity |
|---|---|---|---|
| Hypothesis 1, gap weight relative to policy weight | (T1) | `T1` | difference of ratios |
| Hypothesis 1, direction of the clue | (R1.1) | `R1.1` | difference of ratios |
| Hypothesis 2, gap with and without negative valence | (T2.2) | `T2.2` | difference of ratios |
| Hypothesis 2, valence weight across five groups of the proximity advantage | (T2.3) | `T2.3` | most one-sided minus most even; Wald test |
| Hypothesis 2, valence weight by lean | (R2) | `R2_pooled`, `R2_corruption`, `R2_crime`, `R2_unemployment` | difference of ratios |
| Hypothesis 3, large versus low gap, no labels | (T3) | `T3` | large minus low |
| Hypothesis 3, large versus low gap, same party | (R3.1) | `R3.1` | large minus low |
| Hypothesis 3, repeat of T3 with the weight of valence varying with the policy distance | none | `T3_policy_distance` | large minus low at the mean distance |
| Hypothesis 3, gap favors the candidate or the opponent | (R3.2) | `R3.2` | difference of the two weights |
| Hypothesis 4, no labels low gap versus same party low gap | (T4) | `T4` | difference of ratios; difference of log ratios |
| Hypothesis 4, no labels low gap versus same party, all contests with different positions | (R4.1) | `R4.1` | same |
| Hypothesis 4, all contests with different positions in both | (R4.2) | `R4.2` | same |

`T2.1` is identical to `T1` and has no rows of its own.
