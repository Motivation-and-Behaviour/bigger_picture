# DR-0019: Covariates are imputed within each unit, and screen use within each model

**Status:** Accepted  
**Date:** 2026-11-16 (amended 2026-11-20 and 2026-11-27)  
**Decision makers:** Taren  
**Related issues:** NA

---

## Context

The preregistration says missing screen time, covariates and moderators are imputed by chained equations, 50 times, and combined by Rubin's rules.
The deviations ledger already narrows that: imputation runs within each unit and fills sporadic missingness only.

Three things shape how it can be done.
Datasets differ in what they measure, so a model across datasets would impute values a study never collected.
Some datasets hold hundreds of thousands of rows per wave and dozens of outcome rows.
And the analysis estimates the relation between screen use and each outcome, which an imputation of screen use must contain or it will weaken that relation in the imputed rows.

A first build imputed screen use once per unit, with the outcomes summarised as one score per outcome family.
An independent review deleted observed screen use from real datasets and imputed it back: slopes came out clearly too small, worse than leaving the rows out, because an outcome is only loosely related to its family's score.
The same review found whole age groups imputed where a unit had not asked them the item.
This record describes the design that replaced it.

---

## Decision

**Where.**
Everything is imputed within a stage 1 unit (dataset by wave by country), so every relation an imputation preserves is that unit's.

**Covariates** (sex and the covariates of the further tiers) are imputed once per unit and imputation, by chained equations with predictive mean matching.
Their models read each other, age, the survey weight, one score per outcome family, the unit's screen use, and in a panel the child's own mean on screen use and on those scores over their other waves.
A family's score is the mean of a row's scores in that family, each standardised and turned so that higher is better, with binary and ordinal rows included.
An exposure or a family score the unit knows for too few rows is not in them.

**Screen use** is imputed for each model separately: among the unit's rows that have the model's outcome, a missing exposure is drawn by predictive mean matching from a model holding that outcome, age, sex, the tier covariates (a covariate's unknown values as a group of their own), the survey weight and, in a panel, the child's mean exposure over their other waves.
Age enters as the analysis model can take it: a category each for a few distinct ages, a cubic otherwise.
Where a model also adjusts for the rest of the child's screen use, whichever of the two has gaps is imputed given the other, and where both have gaps the two are imputed in turn.
In a model of moderation (DR-0021) the exposure's model also holds the moderator's score and its product with the outcome (added 27 November 2026).
The analysis model there estimates how the relation between screen use and the outcome differs between groups; an imputation model without that product gives the imputed rows one relation for every group, and the difference shrinks.
In a deletion test on 72 large cells of six real datasets, with a fifth of the exposure deleted and a difference by sex of 0.05 SD per hour added, the unchanged imputation recovered 84 to 85% of the full-data difference, the model with the product 97 to 101%, and the rows that have the exposure alone 95 to 99%.
An exposure is imputed only where the model's own minimum sizes are met by the rows that have it and that the model would keep, so an imputed exposure does not make a model fittable at the first tier; at a further tier, imputed rows can still raise the share of rows with a covariate known past the minimum.

Screen use is imputed for the linear models only, which are the models of continuous outcomes and of ordinal outcomes with five or more levels.
The logistic and proportional-odds models, of binary outcomes and of ordinal outcomes with three or four levels, are fitted on the rows that have the exposure, with their covariates imputed as for every other model.

**Outcomes** are never imputed: a row without an outcome is not analysed for it.

**Sporadic missingness only.**
A variable is imputed where it is known for at least 70% of the rows concerned, on at least 30 rows, with two values or more, and for a child only where it is known for at least half of the unit's children of the same age in whole years.
So an item not asked of an age group is not imputed for it.
A grade or a form that does not follow age is not protected in this way.
Elsewhere a missing value stays missing: a covariate is then dealt with by the covariate tiers, and a row without the exposure is left out of that model.

**Things that cannot change within a child** (sex, ethnicity, minority status) take one value per child in each imputation.
Sex is imputed as female or male; a child recorded as another sex keeps that record.

**How many.**
Five imputations while the engine is developed, 50 for the confirmatory run.
Each imputation's seed comes from the project seed, the unit and the imputation number, and for an exposure from its model too, so any imputation can be made again alone and adding imputations changes none already made.

**Analysis.**
Each imputation is analysed with the stage 1 model, and each unit's slope is combined over imputations by Rubin's rules, with Barnard and Rubin's degrees of freedom.
Stage 2 then pools one slope per unit as before.
A slope that not every imputation could fit is not carried forward.
**What is primary.**
The models on imputed data are the primary analysis at covariate tiers 1 and 2, with the primary models on complete cases beside them as a sensitivity analysis.
The third tier is reported on imputed data and on complete cases side by side, and is described from both: it rests largely on units where a fifth or more of ethnicity is imputed.

**Checks that stop the build.**
An imputed covariate cell was missing before; its value is one its unit observed, or for something that cannot change within a child the child's own record, or failing that a value the dataset holds; nothing is imputed where too little was observed, in the unit or at the child's age; a child's imputed values of something that cannot change agree with each other; the cells are exactly those each imputation recorded filling; and an imputation that was asked for was made.
The models on imputed data take these checks as an input, so none is fitted on imputations that have not passed them.
Whether two imputations are the same draw is not checked on their values, because legitimate imputations can be identical; each imputation's seed is distinct by construction.
An imputed exposure is by construction a value the rows observed.

---

## Rationale

Imputing an exposure inside each model makes the imputation model hold exactly what the analysis model estimates, for every outcome, at the cost of imputing the same child's screen use separately for each outcome.
That cost is small, because only the slope is carried forward, never the imputed value.

A row with a missing exposure adds little to a slope by itself.
The gain from imputing it comes from what else is known about the child, chiefly their other waves, and from removing the bias that arises when the exposure is missing more often for children with particular outcomes.
The larger gain is in the covariate tiers, where a row with screen use and an outcome is otherwise lost for want of one covariate.

Predictive mean matching needs no assumption about the shape of a variable's distribution, which matters for hours of screen use reported in bands.

---

## Alternatives considered

- **Screen use imputed once per unit, with outcomes as family scores.** Built first and rejected on the evidence above.
- **Screen use imputed once per unit with every outcome row in the model.** Each outcome's own gaps would need imputing, and the model grows with the number of outcomes.
- **Panels imputed in wide format, one column per variable and wave.** This is what the plan first said.
  It must impute whole waves a child did not attend, only to discard them, and it grows with the square of the number of waves.
  The child's mean over their other waves carries most of the same information.
- **Imputation trees or forests.** They capture interactions and curves without being told to, at many times the cost.
- **Imputing screen use for binary and short ordinal outcomes too.** In simulation the imputed slope was noisier than the complete-case one while claiming a smaller standard error, and complete cases are unbiased for those models where missingness depends on the outcome.
- **Imputing covariates for each outcome's own model, as screen use is.** It would remove the loss of adjustment described below, at a much larger cost in computing; it is left for the publications.
- **A lower or higher threshold than 70%.** At 50% a unit's values rest too much on the model; at 90% little is gained in the covariate tiers.
- **Not imputing screen use, and imputing covariates only.** Simpler and cheaper, and imputing an exposure adds little precision, but the preregistration says screen time is imputed and the analysis already departs from it in several places.
- **Complete cases as the primary analysis.** The plan allows it where imputation is not validated by the freeze, and at the first tier the two barely differ; it would move the preregistered analysis out of the report to the funder.
- **One threshold for the unit only.** It imputes a whole age group that was never asked.

---

## Consequences

- The same child can be given different imputed screen use in the models of different outcomes.
  Each model is valid by itself; the imputed values are not a dataset and are not stored.
- Covariates are imputed from family scores, not from each outcome, so the relation between a covariate and a specific outcome is weakened in the rows where the covariate was imputed.
  A tier then adjusts differently from how it should, usually less.
  In deletion tests on real data, with a fifth of the socioeconomic measure deleted, two independent reviews measured the second tier's slope moving back towards the first tier's by about a twentieth of the gap between them in one test and about a quarter in the other, and by a quarter to three quarters in the worst datasets.
  For binary and short ordinal outcomes, which enter a family's score beside continuous ones, a simulation moved the slope the other way, by up to a fifth of its size with data missing at random.
  The size is small against a slope's own uncertainty, about a tenth to a seventh of a standard error at a fifth missing, and the share actually imputed is under 3% for half the slopes and under 10% for nine in ten.
  The share of an adjusted model's rows with an imputed covariate is recorded for every unit slope and summarised by tier in the imputation report.
  A covariate's imputation leaves out an exposure or a family score that the unit knows for under 70% of its rows, which is so for about a tenth of the second tier's slopes and a third of the third's.
  Imputing covariates for each outcome's own model would remove this, at a much larger cost in computing.
- Imputing a model's exposure added no precision in the test made of it, and pulls slopes a little towards zero.
  In an independent deletion test on four real datasets (amended 20 November 2026 from that test, which replaced earlier and smaller ones), with a fifth of the exposure deleted at random, the imputed slopes of linear models were 1.8% smaller than complete-case slopes on average and 2.8% smaller than the slopes on the full data, which complete cases matched to within 1%.
  The shrinkage was about 2% in the smallest datasets and units, not more; it was 6.5% in one large dataset whose analysis is weighted, where the exposure is drawn without the weights.
  Imputed standard errors equalled complete-case ones and were about 1% too small, and imputed slopes were no closer to the full-data slopes than complete-case slopes were.
  Where deletion depended on an outcome, complete cases were not biased in that test, so it could not show imputation removing a bias; in simulation, with a stronger dependence, imputed slopes were closer to the truth.
  At the shares actually missing, under 3% of a model's rows in the datasets tested, this is negligible for most slopes.
  A slope whose exposure is observed on too few of the outcome's rows is fitted on those rows without imputation, so some slopes rest on a minority of the rows that have the outcome.
- For binary and short ordinal outcomes one review found an imputed exposure made a slope noisier than complete cases while its standard error said otherwise, with intervals covering the truth about nine times in ten; a second review did not reproduce that and found coverage of 93 to 96%.
  Complete cases are unbiased for those models when missingness depends on the outcome, so their exposure is not imputed whichever review is right.
- An exposure is imputed given its own model's outcome only, so missingness that depends on a different outcome is not corrected.
- With a dedicated total, an imputed exposure and an imputed rest need not add up to it.
- The imputation models are linear in their predictors.
  A curve of an outcome over hours of screen use, or a difference in slope between groups, is pulled a little towards a straight line or towards no difference in the imputed rows.
  The curves are also run on observed exposure values only, a sensitivity analysis already in the model list.
- Which covariate a tier uses is settled on the imputed data, so a tier can use a measure that the complete-case rule would have passed over, and a unit can enter a tier it could not enter on complete cases.
  The third tier in particular then rests largely on one dataset with about a fifth of its ethnicity imputed, which has no third-tier fit on complete cases at all, so the two versions of the third tier differ in which datasets they hold as well as in how.
- The rules on what is sporadic look at the unit and the child's age, not at schools or classes, so an item missing for whole schools within a unit is imputed where the unit as a whole passes.
- The survey weight is a predictor; strata and clusters are not, and the imputation models are unweighted.
- Missingness is assumed to be at random given what the models read.
- With five imputations the fraction of information missing is rough; it settles with 50.
- Study-level moderators are not imputed; the child-level ones (sex, the socioeconomic measure, age) are, or are never missing.
- The longitudinal strand, the curves and the stage 2 moderators, including the trend over collection years, are fitted on complete cases, and no convergence diagnostics are kept.
  Wiring those to the imputations is work still to do.

---

## Implementation

- `impute_dataset()` makes one imputation of a dataset's covariates and `apply_imputation()` fills a prepared dataset with it.
- `impute_cell_exposure()` imputes a model's exposure, called from `fit_stage1()`.
- `fit_stage1_imputed()` fits each imputation and combines with `pool_rubin()`.
- `review_imputation()` holds the checks, and `analysis/reports/imputation.qmd` reports what was imputed.
- Settings: `imputations`, `imputation_iterations`, `impute_min_observed`, `impute_min_observed_age`, `impute_min_correlation`, `impute_exposure_models`.
- Model list rows `sens_complete_case` and `covariates_tier3_complete_case` are the complete-case analyses reported beside the imputed ones.
- A value of screen use that was excluded is not imputed: its row is left out of that exposure's models (DR-0011, amended 2 December 2026).
- The sensitivity analyses that change a dataset's prepared tables without changing its rows (`vary_prepared()`) use the stored imputations of its covariates, and each model's screen use is imputed afresh on the changed data; only the first covariate tier is fitted, so sex is the one imputed covariate that enters, and it is not imputed again for each variant.
  The analysis that keeps every trial arm has rows the main analysis leaves out, so its datasets are imputed again.
- Where a model adjusts for something beyond the tier covariates (the trial arm; the family tier's covariates), that is in the exposure's model too, as a predictor; the family tier's covariates are not themselves imputed.
- `tests/testthat/test-analysis-imputation.R` holds the known answers, among them a case where complete cases are biased and imputation is not, and a case where an outcome is unrelated to the rest of its family and its slope is not weakened.

---

## Related decisions

- DR-0010: two-stage analysis.
- DR-0015: what the models adjust for.
