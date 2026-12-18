# Reporting simulation results

## From a design to a report

This example follows one study from prior and hypothetical-data
evaluations to simulation tables and plots. The layouts address the
Bayer, Boehringer Ingelheim (BI), and Merck examples collected during
the table-reporting discussion, including a PMDA-style overview.
Numerical simulation results are illustrative: the original sponsors’
models and simulation inputs are not available.

The reporting workflow has three parts: retain evaluated objects,
assemble unrounded reporting tibbles, and render them with
[`report_table()`](https://docs.crmpack.org/reference/report_table.md).
Changing a label or rendering engine does not rerun MCMC. For HTML
output we use `gt` when installed, showing native row sections and
column spanners. Other output uses the always-available markdown
renderer; `gt` remains optional.

## Define the study

We use four illustrative doses and a target DLT probability interval of
20–35%. The stopping rules have explicit report labels, including a rule
that stops when the next-dose rule finds no admissible dose. This last
event is reported separately from the beta-rule toxicity stop.

\
`empty_data`` ``<-`` `[`Data`](https://docs.crmpack.org/reference/Data-class.md)`(``doseGrid ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``50``, ``100``, ``200``, ``400``)``)`\
`target`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.20``, ``0.35``)`\
`model`` ``<-`` `[`LogisticLogNormal`](https://docs.crmpack.org/reference/LogisticLogNormal-class.md)`(`\
`  mean ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.85``, ``1``)``,`\
`  cov ``=`` `[`matrix`](https://rdrr.io/r/base/matrix.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``-``0.5``, ``-``0.5``, ``1``)``, nrow ``=`` ``2``)``,`\
`  ref_dose ``=`` ``200`\
`)`\
`design`` ``<-`` `[`Design`](https://docs.crmpack.org/reference/Design-class.md)`(`\
`  model ``=`` ``model``,`\
`  nextBest ``=`` `[`NextBestNCRM`](https://docs.crmpack.org/reference/NextBestNCRM-class.md)`(`\
`    target ``=`` ``target``,`\
`    overdose ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``target``[``2``]``, ``1``)``,`\
`    max_overdose_prob ``=`` ``0.25`\
`  ``)``,`\
`  stopping ``=`` `[`StoppingLowestDoseHSRBeta`](https://docs.crmpack.org/reference/StoppingLowestDoseHSRBeta-class.md)`(`\
`    target ``=`` ``target``[``2``]``,`\
`    prob ``=`` ``0.90``,`\
`    report_label ``=`` ``"Lowest dose unsafe"`\
`  ``)`` ``|`\
`    `[`StoppingMissingDose`](https://docs.crmpack.org/reference/StoppingMissingDose-class.md)`(``report_label ``=`` ``"No admissible dose"``)`` ``|`\
`    `[`StoppingMinPatients`](https://docs.crmpack.org/reference/StoppingMinPatients-class.md)`(``nPatients ``=`` ``18``, report_label ``=`` ``"Maximum sample size"``)``,`\
`  increments ``=`` `[`IncrementsRelative`](https://docs.crmpack.org/reference/IncrementsRelative-class.md)`(``intervals ``=`` ``0``, increments ``=`` ``1``)``,`\
`  cohort_size ``=`` `[`CohortSizeConst`](https://docs.crmpack.org/reference/CohortSizeConst-class.md)`(``3``)``,`\
`  data ``=`` ``empty_data``,`\
`  startingDose ``=`` ``50`\
`)`\
`mcmc_options`` ``<-`` `[`McmcOptions`](https://docs.crmpack.org/reference/McmcOptions-class.md)`(``burnin ``=`` ``100``, step ``=`` ``1``, samples ``=`` ``500``)`

These short chains and the small simulation count below keep the example
quick. A study report needs adequate posterior sampling, convergence
assessment, and many more simulated trials to control Monte Carlo error.

## Characterize the prior

Sample once from the model with empty data. The BI-style prior table
includes mean, SD, quantiles, and interval probabilities at each dose.
Intervals are left-closed and right-open, with the final upper endpoint
included. These are probabilities on a 0–1 scale, rather than
percentages.

\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``966``)`\
`prior_samples`` ``<-`` `[`mcmc`](https://docs.crmpack.org/reference/mcmc.md)`(``empty_data``, ``model``, ``mcmc_options``)`

\
`prior_table`` ``<-`` `[`report_prob_summary`](https://docs.crmpack.org/reference/report_prob_summary.md)`(`\
`  ``prior_samples``,`\
`  ``model``,`\
`  ``empty_data``,`\
`  quantiles ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.025``, ``0.5``, ``0.975``)``,`\
`  intervals ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``target``, ``1``)`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``prior_table``, format ``=`` ``report_format``, digits ``=`` ``3``)`

[TABLE]

The Bayer-style prior definition plot can show a mean or median and a
chosen credible interval, with a target band or a single target rate.
Random curves use a complete parameter draw across all doses.

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(`\
`  ``prior_samples``,`\
`  ``model``,`\
`  ``empty_data``,`\
`  statistic ``=`` ``"mean"``,`\
`  level ``=`` ``0.95``,`\
`  target ``=`` ``target`\
`)`

![plot of chunk
reporting-prior-plot](reporting-simulation-results-figures/reporting-prior-plot-1.svg)

plot of chunk reporting-prior-plot

\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``967``)`\
[`plot_prior_draws`](https://docs.crmpack.org/reference/plot_prior_draws.md)`(``prior_samples``, ``model``, ``empty_data``, n ``=`` ``100``)`

![plot of chunk
reporting-prior-draws](reporting-simulation-results-figures/reporting-prior-draws-1.svg)

plot of chunk reporting-prior-draws

## Define the true toxicity scenarios

These six rows reproduce the assumed DLT probabilities in Bayer’s safety
scenario table (Table 10-3 in the discussion notes). Dose amounts are
illustrative. [`approxfun()`](https://rdrr.io/r/stats/approxfun.html)
supplies a truth function for each row; the same functions drive both
the table and the simulations, preventing mismatched scenario
definitions.

\
`true_probabilities`` ``<-`` `[`rbind`](https://rdrr.io/r/base/cbind.html)`(`\
`  ``"T1 (First)"`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.30``, ``0.45``, ``0.50``, ``0.55``)``,`\
`  ``"T2 (Early)"`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.25``, ``0.30``, ``0.45``, ``0.50``)``,`\
`  ``"T3 (Late)"`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.05``, ``0.17``, ``0.30``, ``0.45``)``,`\
`  ``"T4 (Last)"`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.17``, ``0.20``, ``0.25``, ``0.30``)``,`\
`  ``"T5 (Safe)"`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.04``, ``0.06``, ``0.08``, ``0.10``)``,`\
`  ``"T6 (Toxic)"`` ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.45``, ``0.50``, ``0.55``, ``0.60``)`\
`)`\
`truth_functions`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(`[`seq_len`](https://rdrr.io/r/base/seq.html)`(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``true_probabilities``)``)``, ``function``(``i``)`` ``{`\
`  `[`approxfun`](https://rdrr.io/r/stats/approxfun.html)`(``empty_data``@``doseGrid``, ``true_probabilities``[``i``, ``]``, rule ``=`` ``2``)`\
`}``)`\
[`names`](https://rdrr.io/r/base/names.html)`(``truth_functions``)`` ``<-`` `[`rownames`](https://rdrr.io/r/base/colnames.html)`(``true_probabilities``)`\
`truths`` ``<-`` `[`ToxicityScenarios`](https://docs.crmpack.org/reference/ToxicityScenarios-class.md)`(`\
`  scenarios ``=`` ``truth_functions``,`\
`  dose_grid ``=`` ``empty_data``@``doseGrid``,`\
`  target ``=`` ``target`\
`)`

A single target DLT probability is also supported, for example
`target = 0.30`, in both `ToxicityScenarios` and
`SimulationsSummaryList`. For a single target, the correct MTD is the
**highest dose on the scenario’s dose grid whose true DLT probability is
at or below target**. Lower doses are classified as under and higher
doses as over. Thus, if 20 mg has 25% DLT probability and 30 mg has 31%,
a 30% target makes 20 mg correct and 30 mg over. A dose exactly at 30%
qualifies. If all doses are at or below target, the highest dose is
correct. If all doses exceed target, all dose recommendations are over
and no recommendation is the correct decision. Correct-decision
percentages use all simulated trials as the denominator. No
recommendation is also reported separately, so it overlaps with correct
decisions in the all-toxic case; those percentages need not sum to 100.
For interval targets, classification continues to use the true
probability relative to the inclusive interval bounds. Scenario plots
show a horizontal line for a single target and a shaded band for an
interval; `NULL` omits the reference in `ToxicityScenarios`. Targets
must be supplied separately to the scenario container and the simulation
summary collection.

\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``truths``, digits ``=`` ``2``)`

| Scenario   | Dose 50 | Dose 100 | Dose 200 | Dose 400 |
|:-----------|--------:|---------:|---------:|---------:|
| T1 (First) |    0.30 |     0.45 |     0.50 |     0.55 |
| T2 (Early) |    0.25 |     0.30 |     0.45 |     0.50 |
| T3 (Late)  |    0.05 |     0.17 |     0.30 |     0.45 |
| T4 (Last)  |    0.17 |     0.20 |     0.25 |     0.30 |
| T5 (Safe)  |    0.04 |     0.06 |     0.08 |     0.10 |
| T6 (Toxic) |    0.45 |     0.50 |     0.55 |     0.60 |

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``truths``)`

![plot of chunk
reporting-truth-plot](reporting-simulation-results-figures/reporting-truth-plot-1.svg)

plot of chunk reporting-truth-plot

This single-agent table also supplies the single-arm counterpart of BI’s
scenario definition table. Combination truth grids and hierarchical OC
arm subcolumns are deferred; do not interpret these six curves as
separate treatment arms.

## Evaluate hypothetical trial data

A hypothetical data scenario is an observed trial snapshot, distinct
from a true toxicity scenario. Evaluate each snapshot with
[`scenario()`](https://docs.crmpack.org/reference/scenario.md) once,
then bind the resulting `DataScenario` objects. This reproduces the BI
trial-realizations layout for one arm, including current-dose overdose
probability and posterior interval probabilities at the proposed next
dose.

\
`hypothetical_data`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`  ``"3 patients, 0 DLTs"`` ``=`` `[`Data`](https://docs.crmpack.org/reference/Data-class.md)`(`\
`    x ``=`` `[`rep`](https://rdrr.io/r/base/rep.html)`(``50``, ``3``)``,`\
`    y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``0``, ``0``)``,`\
`    doseGrid ``=`` ``empty_data``@``doseGrid`\
`  ``)``,`\
`  ``"3 patients, 1 DLT"`` ``=`` `[`Data`](https://docs.crmpack.org/reference/Data-class.md)`(`\
`    x ``=`` `[`rep`](https://rdrr.io/r/base/rep.html)`(``50``, ``3``)``,`\
`    y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``0``, ``1``)``,`\
`    doseGrid ``=`` ``empty_data``@``doseGrid`\
`  ``)``,`\
`  ``"3 patients, 3 DLTs"`` ``=`` `[`Data`](https://docs.crmpack.org/reference/Data-class.md)`(`\
`    x ``=`` `[`rep`](https://rdrr.io/r/base/rep.html)`(``50``, ``3``)``,`\
`    y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``1``, ``1``)``,`\
`    doseGrid ``=`` ``empty_data``@``doseGrid`\
`  ``)`\
`)`\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``968``)`\
`evaluated_data`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``hypothetical_data``, ``function``(``data``)`` ``{`\
`  `[`scenario`](https://docs.crmpack.org/reference/scenario.md)`(``design``, data ``=`` ``data``, mcmcOptions ``=`` ``mcmc_options``)`\
`}``)`

\
`data_table`` ``<-`` `[`report_data_scenarios`](https://docs.crmpack.org/reference/report_data_scenarios.md)`(`\
`  ``evaluated_data``,`\
`  probabilities ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"underdosing"``, ``"target"``, ``"overdose"``)`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(`\
`  ``data_table``,`\
`  format ``=`` ``report_format``,`\
`  probability_labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    underdosing ``=`` ``"P(UDS)"``,`\
`    target ``=`` ``"P(TDS)"``,`\
`    overdose ``=`` ``"P(ODS)"`\
`  ``)``,`\
`  digits ``=`` ``3`\
`)`

[TABLE]

`NextBestNCRM` reports underdose probability directly from posterior
samples as P(toxicity \< the lower target boundary), alongside target
and overdose probabilities. With a target interval of 20–35% and
overdose interval (35%, 1\], these probabilities partition all draws.
With other interval configurations there can be gaps; underdose
probability is never inferred by subtraction. Only request probabilities
returned by the chosen rule. For a stopped trial the rendered action is
**Stop**, and proposed-dose probabilities are suppressed; the unrounded
tibble retains the evaluated values. Combination and hierarchical
`DataScenario` results can use this same reporter, which retains
component doses and displays real arm names.

## Simulate and cache the summaries

Run the same design under each truth.
[`simulate()`](https://rdrr.io/r/stats/simulate.html) stores its truth
and stopping metadata;
[`SimulationsSummaryList()`](https://docs.crmpack.org/reference/SimulationsSummaryList-class.md)
computes and caches each scenario’s summary. All subsequent tables and
plots reuse this collection.

\
`nsim`` ``<-`` ``12L`\
`simulations`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(`[`seq_along`](https://rdrr.io/r/base/seq.html)`(``truth_functions``)``, ``function``(``i``)`` ``{`\
`  `[`simulate`](https://rdrr.io/r/stats/simulate.html)`(`\
`    ``design``,`\
`    truth ``=`` ``truth_functions``[[``i``]``]``,`\
`    nsim ``=`` ``nsim``,`\
`    seed ``=`` ``970`` ``+`` ``i``,`\
`    mcmcOptions ``=`` ``mcmc_options``,`\
`    parallel ``=`` ``FALSE`\
`  ``)`\
`}``)`\
[`names`](https://rdrr.io/r/base/names.html)`(``simulations``)`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``truth_functions``)`\
`oc`` ``<-`` `[`SimulationsSummaryList`](https://docs.crmpack.org/reference/SimulationsSummaryList-class.md)`(`\
`  ``simulations``,`\
`  target ``=`` ``target``,`\
`  stop_categories ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    Toxicity ``=`` ``"Lowest dose unsafe"``,`\
``     `Max patients`  ```=`` ``"Maximum sample size"``,`\
`    Other ``=`` ``"No admissible dose"`\
`  ``)`\
`)`

## Bayer: an extended operating-characteristics table

Select statistics by registry name and control labels and headers
programmatically. Here per-dose counts use mean (SD); set `sd = FALSE`
for means only. Quantiles are the 10th and 90th percentiles.

\
`# Supplied rule labels are used automatically.`\
`bayer_oc`` ``<-`` `[`SimulationsSummaryList`](https://docs.crmpack.org/reference/SimulationsSummaryList-class.md)`(`\
`  ``simulations``,`\
`  target ``=`` ``target`\
`)`\
`bayer`` ``<-`` `[`report_oc_overview`](https://docs.crmpack.org/reference/report_oc_overview.md)`(`\
`  ``bayer_oc``,`\
`  stats ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``"prop_stop_by_label"``,`\
`    ``"dose_selection"``,`\
`    ``"prop_mtd_correct"``,`\
`    ``"n_pat_mean_sd"``,`\
`    ``"n_pat_minmax"``,`\
`    ``"n_pat_quantiles"``,`\
`    ``"n_above_target_mean_sd"``,`\
`    ``"n_above_target_minmax"``,`\
`    ``"n_above_target_quantiles"``,`\
`    ``"n_cohorts_mean_sd"``,`\
`    ``"n_cohorts_minmax"``,`\
`    ``"n_cohorts_quantiles"``,`\
`    ``"n_pat_per_dose"``,`\
`    ``"n_dlt_per_dose"`\
`  ``)``,`\
`  sd ``=`` ``TRUE``,`\
`  quantiles ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.1``, ``0.9``)``,`\
`  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    n_pat_mean_sd ``=`` ``"Mean (SD)"``,`\
`    n_pat_minmax ``=`` ``"Min–max"``,`\
`    n_pat_quantiles ``=`` ``"10th/90th percentiles"``,`\
`    n_above_target_mean_sd ``=`` ``"Mean (SD)"``,`\
`    n_above_target_minmax ``=`` ``"Min–max"``,`\
`    n_above_target_quantiles ``=`` ``"10th/90th percentiles"``,`\
`    n_cohorts_mean_sd ``=`` ``"Mean (SD)"``,`\
`    n_cohorts_minmax ``=`` ``"Min–max"``,`\
`    n_cohorts_quantiles ``=`` ``"10th/90th percentiles"`\
`  ``)``,`\
`  row_groups ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    prop_stop_by_label ``=`` ``"Stop reason (%)"``,`\
`    dose_selection ``=`` ``"Dose selection (%)"``,`\
`    prop_mtd_correct ``=`` ``"Correct dose selected (%)"``,`\
`    n_pat_mean_sd ``=`` ``"Total patients"``,`\
`    n_pat_minmax ``=`` ``"Total patients"``,`\
`    n_pat_quantiles ``=`` ``"Total patients"``,`\
`    n_above_target_mean_sd ``=`` ``"Patients above target"``,`\
`    n_above_target_minmax ``=`` ``"Patients above target"``,`\
`    n_above_target_quantiles ``=`` ``"Patients above target"``,`\
`    n_cohorts_mean_sd ``=`` ``"Duration proxy (escalation cohorts)"``,`\
`    n_cohorts_minmax ``=`` ``"Duration proxy (escalation cohorts)"``,`\
`    n_cohorts_quantiles ``=`` ``"Duration proxy (escalation cohorts)"``,`\
`    n_pat_per_dose ``=`` ``"Patients per dose, mean (SD)"``,`\
`    n_dlt_per_dose ``=`` ``"DLTs per dose, mean (SD)"`\
`  ``)``,`\
`  title ``=`` ``"Bayer-style operating characteristics"``,`\
`  spanner ``=`` `[`sprintf`](https://rdrr.io/r/base/sprintf.html)`(``"%d trials per scenario; target 20–35%%"``, ``nsim``)`\
`)`\
`bayer_table`` ``<-`` `[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``bayer``, format ``=`` ``report_format``)`\
`if`` ``(``report_format`` ``==`` ``"gt"``)`` ``{`\
`  ``bayer_table`` ``<-`` ``gt``::`[`tab_options`](https://gt.rstudio.com/reference/tab_options.html)`(``bayer_table``, row_group.as_column ``=`` ``TRUE``)`\
`}`\
`bayer_table`

[TABLE]

The Bayer collection uses the default `stop_categories = NULL`, so each
supplied `report_label` appears in the stop reasons. The PMDA collection
explicitly maps labels to categories. `row_groups` maps statistic IDs to
section labels; a nested named vector can override the group of an
individual row. Grouped rows display their row names without repeating
the statistic prefix. The gt option `row_group.as_column = TRUE` places
group labels in the left stub, closer to the PDF’s criterion/category
layout; the default places section headings above the rows. Categories
count the union of activated rules within each trial and can overlap.
Dose selection is a percentage of all simulated trials, including
**None**.

The screenshot’s special “highest planned dose safe” outcome requires a
separate rule-based definition: selecting the highest dose alone does
not establish it. Likewise, below-target scenarios are not automatically
successful highest-dose selections. Recorded duration mean/SD is
available as `duration_mean_sd` for `DASimulations`, in its recorded
units; this ordinary `Design` has no elapsed-time measure. The table
instead summarizes the number of non-backfill dose escalation cohorts as
a duration proxy (`n_cohorts_mean_sd`, `n_cohorts_minmax`, and
`n_cohorts_quantiles`). Each distinct cohort ID with non-backfill
patients counts once, including successive cohorts at the same dose;
this is not elapsed time. Patients above target and escalation cohorts
use the same three summaries as total patients. The next example
illustrates custom statistics; the above-target range and quantiles are
also available directly as `n_above_target_minmax` and
`n_above_target_quantiles`.

\
`above_range`` ``<-`` `[`OCStat`](https://docs.crmpack.org/reference/OCStat.md)`(`\
`  label ``=`` ``"Patients above target, min–max"``,`\
`  fun ``=`` ``function``(``sims``, ``summary``, ``scenario``)`` `[`range`](https://rdrr.io/r/base/range.html)`(``summary``@``n_above_target``)``,`\
`  format ``=`` ``"[%.0f–%.0f]"`\
`)`\
`above_quantiles`` ``<-`` `[`OCStat`](https://docs.crmpack.org/reference/OCStat.md)`(`\
`  label ``=`` ``"Patients above target, 10th/90th percentiles"``,`\
`  fun ``=`` ``function``(``sims``, ``summary``, ``scenario``)`` ``{`\
`    `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``summary``@``n_above_target``, `[`c`](https://rdrr.io/r/base/c.html)`(``0.1``, ``0.9``)``, names ``=`` ``FALSE``)`\
`  ``}``,`\
`  format ``=`` ``"[%.1f–%.1f]"`\
`)`\
[`report_oc_overview`](https://docs.crmpack.org/reference/report_oc_overview.md)`(`\
`  ``oc``,`\
`  stats ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    ``"n_above_target_mean_sd"``,`\
`    range ``=`` ``above_range``,`\
`    quantiles ``=`` ``above_quantiles`\
`  ``)``,`\
`  format ``=`` ``"kable"`\
`)`

| Statistic | T1 (First) | T2 (Early) | T3 (Late) | T4 (Last) | T5 (Safe) | T6 (Toxic) |
|:---|---:|---:|---:|---:|---:|---:|
| Patients above target, mean (SD) | 3.0 (5.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 7.5 (5.9) |
| Patients above target, min–max | \[0–15\] | \[0–0\] | \[0–0\] | \[0–0\] | \[0–0\] | \[3–18\] |
| Patients above target, 10th/90th percentiles | \[0.0–8.7\] | \[0.0–0.0\] | \[0.0–0.0\] | \[0.0–0.0\] | \[0.0–0.0\] | \[3.0–17.7\] |

## BI: outcome classification and sample-size ranges

BI’s table reports selection below, within, and above the target
interval, no final recommendation, and patient/DLT means and ranges. The
percentages use all trials as denominator.
[`report_transpose()`](https://docs.crmpack.org/reference/report_transpose.md)
places scenarios in rows, as in the BI screenshot. This is a single-arm
counterpart; hierarchical OC arm subcolumns are not implemented. Means
and min/max remain separate columns.

\
`bi`` ``<-`` `[`report_oc_overview`](https://docs.crmpack.org/reference/report_oc_overview.md)`(`\
`  ``oc``,`\
`  stats ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``"prop_mtd_under"``,`\
`    ``"prop_mtd_correct"``,`\
`    ``"prop_mtd_over"``,`\
`    ``"prop_mtd_none"``,`\
`    ``"n_pat_mean"``,`\
`    ``"n_pat_minmax"``,`\
`    ``"n_dlt_mean"``,`\
`    ``"n_dlt_minmax"`\
`  ``)``,`\
`  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``prop_mtd_none ``=`` ``"No final recommendation (%)"``)``,`\
`  title ``=`` ``"BI-style operating characteristics"`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(`[`report_transpose`](https://docs.crmpack.org/reference/report_transpose.md)`(``bi``)``, format ``=`` ``report_format``)`

| BI-style operating characteristics |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|
| Scenario | MTD underestimated (%) | MTD correct (%) | MTD overestimated (%) | No final recommendation (%) | Patients mean | Patients minmax | DLTs mean | DLTs minmax |
| T1 (First) | 0.0 | 25.0 | 8.3 | 66.7 | 9.0 | \[3, 18\] | 3.1 | \[1, 6\] |
| T2 (Early) | 0.0 | 25.0 | 0.0 | 75.0 | 10.2 | \[3, 18\] | 3.2 | \[2, 7\] |
| T3 (Late) | 75.0 | 25.0 | 0.0 | 0.0 | 18.0 | \[18, 18\] | 3.1 | \[0, 5\] |
| T4 (Last) | 0.0 | 75.0 | 0.0 | 25.0 | 14.2 | \[3, 18\] | 2.7 | \[1, 5\] |
| T5 (Safe) | 100.0 | 0.0 | 0.0 | 0.0 | 18.0 | \[18, 18\] | 1.5 | \[0, 4\] |
| T6 (Toxic) | 0.0 | 0.0 | 16.7 | 83.3 | 7.5 | \[3, 18\] | 3.2 | \[1, 6\] |

## Merck and PMDA: overview and per-dose detail

The default overview supplies six PMDA-style metrics. The built-in
`prop_stop_max_patients` counts maximum-size rule activations, even when
a dose is recommended. To match the notes’ narrower “maximum patients
**without MTD**” row, calculate the joint event explicitly. Adding
stopping-category percentages would double-count overlaps and would not
calculate this event.

\
`max_without_mtd`` ``<-`` `[`OCStat`](https://docs.crmpack.org/reference/OCStat.md)`(`\
`  label ``=`` ``"Maximum patients without MTD (%)"``,`\
`  fun ``=`` ``function``(``sims``, ``summary``, ``scenario``)`` ``{`\
`    ``100`` ``*`` `[`mean`](https://rdrr.io/r/base/mean.html)`(``sims``@``stop_report``[``, ``"Maximum sample size"``]`` ``&`` `[`is.na`](https://rdrr.io/r/base/NA.html)`(``sims``@``doses``)``)`\
`  ``}``,`\
`  format ``=`` ``"%.1f"`\
`)`\
`pmda`` ``<-`` `[`report_oc_overview`](https://docs.crmpack.org/reference/report_oc_overview.md)`(`\
`  ``oc``,`\
`  stats ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    ``"n_pat_mean"``,`\
`    ``"n_dlt_mean"``,`\
`    ``"prop_stop_tox"``,`\
`    ``"prop_mtd_correct"``,`\
`    max_without_mtd ``=`` ``max_without_mtd``,`\
`    ``"prop_mtd_over"`\
`  ``)``,`\
`  title ``=`` ``"Merck / PMDA-style overview"``,`\
`  spanner ``=`` `[`sprintf`](https://rdrr.io/r/base/sprintf.html)`(``"Simulation results: %d trials; target 20–35%%"``, ``nsim``)`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``pmda``, format ``=`` ``report_format``)`

[TABLE]

\
`merck`` ``<-`` `[`report_oc_detail`](https://docs.crmpack.org/reference/report_oc_detail.md)`(`\
`  ``oc``,`\
`  sd ``=`` ``TRUE``,`\
`  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    n_dlt_per_dose ``=`` ``"Patients with DLTs, mean (SD)"``,`\
`    n_pat_per_dose ``=`` ``"Patients, mean (SD)"`\
`  ``)``,`\
`  title ``=`` ``"Merck-style per-dose operating characteristics"`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``merck``, format ``=`` ``report_format``)`

| Merck-style per-dose operating characteristics |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|
|  | 50 | 100 | 200 | 400 | SUM | STOP | MAX |
| T1 (First) |  |  |  |  |  |  |  |
| Patients with DLTs, mean (SD) | 1.8 (1.0) | 1.1 (1.7) | 0.2 (0.6) | 0.0 (0.0) | 3.1 (1.7) | — | — |
| Patients, mean (SD) | 6.0 (4.8) | 2.5 (3.8) | 0.5 (1.7) | 0.0 (0.0) | 9.0 (7.1) | — | — |
| Dose selected: | 25.0 | 8.3 | 0.0 | 0.0 | — | 0.0 | 33.3 |
| True P(DLT): | 0.300 | 0.450 | 0.500 | 0.550 | — | — | — |
| T2 (Early) |  |  |  |  |  |  |  |
| Patients with DLTs, mean (SD) | 2.8 (1.6) | 0.5 (1.0) | 0.0 (0.0) | 0.0 (0.0) | 3.2 (1.8) | — | — |
| Patients, mean (SD) | 8.5 (5.6) | 1.8 (4.3) | 0.0 (0.0) | 0.0 (0.0) | 10.2 (6.5) | — | — |
| Dose selected: | 16.7 | 8.3 | 0.0 | 0.0 | — | 0.0 | 33.3 |
| True P(DLT): | 0.250 | 0.300 | 0.450 | 0.500 | — | — | — |
| T3 (Late) |  |  |  |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 2.1 (1.6) | 1.0 (1.2) | 0.0 (0.0) | 3.1 (1.2) | — | — |
| Patients, mean (SD) | 3.0 (0.0) | 11.5 (4.2) | 3.5 (4.2) | 0.0 (0.0) | 18.0 (0.0) | — | — |
| Dose selected: | 0.0 | 75.0 | 25.0 | 0.0 | — | 0.0 | 100.0 |
| True P(DLT): | 0.050 | 0.170 | 0.300 | 0.450 | — | — | — |
| T4 (Last) |  |  |  |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.9 (0.8) | 1.3 (1.8) | 0.4 (1.0) | 0.0 (0.0) | 2.7 (1.2) | — | — |
| Patients, mean (SD) | 5.5 (2.8) | 7.5 (5.0) | 1.2 (3.0) | 0.0 (0.0) | 14.2 (6.8) | — | — |
| Dose selected: | 0.0 | 66.7 | 8.3 | 0.0 | — | 0.0 | 75.0 |
| True P(DLT): | 0.170 | 0.200 | 0.250 | 0.300 | — | — | — |
| T5 (Safe) |  |  |  |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.1 (0.3) | 0.5 (0.9) | 0.9 (1.0) | 0.0 (0.0) | 1.5 (1.1) | — | — |
| Patients, mean (SD) | 3.2 (0.9) | 8.5 (4.8) | 6.2 (5.0) | 0.0 (0.0) | 18.0 (0.0) | — | — |
| Dose selected: | 0.0 | 41.7 | 58.3 | 0.0 | — | 0.0 | 100.0 |
| True P(DLT): | 0.040 | 0.060 | 0.080 | 0.100 | — | — | — |
| T6 (Toxic) |  |  |  |  |  |  |  |
| Patients with DLTs, mean (SD) | 2.5 (1.2) | 0.8 (1.4) | 0.0 (0.0) | 0.0 (0.0) | 3.2 (1.4) | — | — |
| Patients, mean (SD) | 5.5 (3.3) | 2.0 (4.5) | 0.0 (0.0) | 0.0 (0.0) | 7.5 (5.9) | — | — |
| Dose selected: | 8.3 | 8.3 | 0.0 | 0.0 | — | 25.0 | 16.7 |
| True P(DLT): | 0.450 | 0.500 | 0.550 | 0.600 | — | — | — |

**SUM** uses each trial’s total for patient and DLT count rows. Its SD
is the SD of those totals, rather than the sum of per-dose SDs. **STOP**
and **MAX** appear only on the selection row and count toxicity and
maximum-size rule activations. They can overlap with one another and
with dose recommendations, so this row is not a partition summing to
100%. Selection and stopping entries are percentages; true P(DLT)
remains on the 0–1 scale. Inapplicable cells display an em dash.

## Plot selection and patients per dose

The reporting collection gives scenario-faceted selection percentages
and mean patient counts, including zero-count doses. These complement
the tables.

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``oc``, type ``=`` ``"doseSelected"``, ncol ``=`` ``2``)`

![plot of chunk
reporting-selection-plot](reporting-simulation-results-figures/reporting-selection-plot-1.svg)

plot of chunk reporting-selection-plot

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``oc``, type ``=`` ``"nPatients"``, ncol ``=`` ``2``)`

![plot of chunk
reporting-patients-plot](reporting-simulation-results-figures/reporting-patients-plot-1.svg)

plot of chunk reporting-patients-plot

Use `plot_type` to display the distribution of per-trial patient counts
at each dose. Each trial contributes one count per grid dose, including
zero when that dose was unvisited. These plots share the same scenario
facets as the barplots.

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``oc``, type ``=`` ``"nPatients"``, plot_type ``=`` ``"boxplot"``, ncol ``=`` ``2``)`

![plot of chunk
reporting-patient-distributions](reporting-simulation-results-figures/reporting-patient-distributions-1.svg)

plot of chunk reporting-patient-distributions

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``oc``, type ``=`` ``"nPatients"``, plot_type ``=`` ``"violin"``, ncol ``=`` ``2``)`

![plot of chunk
reporting-patient-distributions](reporting-simulation-results-figures/reporting-patient-distributions-2.svg)

plot of chunk reporting-patient-distributions

## Reporting combined stopping rules

A user-defined combination of existing crmPack rules uses the same
reporting interface as a single rule. This separate example uses a dose
grid containing 10 and 80; it does not change the study simulated
elsewhere in this document. Give each `StoppingSpecificDose` wrapper a
meaningful `report_label`: the wrapper supplies the reported label,
replacing the wrapped rule’s label.

\
`# Stop if highest dose 80 is safe.`\
`highest_dose_safe`` ``<-`` `[`StoppingSpecificDose`](https://docs.crmpack.org/reference/StoppingSpecificDose-class.md)`(`\
`  rule ``=`` `[`StoppingTargetProb`](https://docs.crmpack.org/reference/StoppingTargetProb-class.md)`(``target ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``0.3``)``, prob ``=`` ``0.8``)``,`\
`  dose ``=`` ``80``,`\
`  report_label ``=`` ``"Highest dose safe"`\
`)`\
`# Stop if lowest dose 10 is toxic.`\
`lowest_dose_toxic`` ``<-`` `[`StoppingSpecificDose`](https://docs.crmpack.org/reference/StoppingSpecificDose-class.md)`(`\
`  rule ``=`` `[`StoppingTargetProb`](https://docs.crmpack.org/reference/StoppingTargetProb-class.md)`(``target ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.3``, ``1``)``, prob ``=`` ``0.8``)``,`\
`  dose ``=`` ``10``,`\
`  report_label ``=`` ``"Lowest dose toxic"`\
`)`\
`# The | operator constructs StoppingAny; & constructs StoppingAll.`\
`boundary_stop`` ``<-`` ``highest_dose_safe`` ``|`` ``lowest_dose_toxic`\
`boundary_stop``@``report_label`` ``<-`` ``"Either boundary condition"`\
`# Use an explicit list to retain the boundary composite as a nested rule.`\
`combined_stop`` ``<-`` `[`StoppingAny`](https://docs.crmpack.org/reference/StoppingAny-class.md)`(`[`list`](https://rdrr.io/r/base/list.html)`(`\
`  ``boundary_stop``,`\
`  `[`StoppingMissingDose`](https://docs.crmpack.org/reference/StoppingMissingDose-class.md)`(``report_label ``=`` ``"No admissible dose"``)``,`\
`  `[`StoppingMinPatients`](https://docs.crmpack.org/reference/StoppingMinPatients-class.md)`(``nPatients ``=`` ``18``, report_label ``=`` ``"Maximum sample size"``)`\
`)``)`\
`combined_design`` ``<-`` ``design`\
`combined_design``@``data`` ``<-`` `[`Data`](https://docs.crmpack.org/reference/Data-class.md)`(``doseGrid ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``10``, ``20``, ``40``, ``80``)``)`\
`combined_design``@``startingDose`` ``<-`` ``10`\
`combined_design``@``model`` ``<-`` `[`LogisticLogNormal`](https://docs.crmpack.org/reference/LogisticLogNormal-class.md)`(`\
`  mean ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.85``, ``1``)``,`\
`  cov ``=`` `[`matrix`](https://rdrr.io/r/base/matrix.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``-``0.5``, ``-``0.5``, ``1``)``, nrow ``=`` ``2``)``,`\
`  ref_dose ``=`` ``40`\
`)`\
`combined_design``@``stopping`` ``<-`` ``combined_stop`\
`combined_sims`` ``<-`` `[`simulate`](https://rdrr.io/r/stats/simulate.html)`(`\
`  ``combined_design``,`\
`  truth ``=`` ``function``(``dose``)`` `[`rep`](https://rdrr.io/r/base/rep.html)`(``0.5``, `[`length`](https://rdrr.io/r/base/length.html)`(``dose``)``)``,`\
`  nsim ``=`` ``10L``,`\
`  seed ``=`` ``980``,`\
`  mcmcOptions ``=`` ``mcmc_options``,`\
`  parallel ``=`` ``FALSE`\
`)`\
`# Show each labelled composite and component separately.`\
[`report_stop_reasons`](https://docs.crmpack.org/reference/report_simulations.md)`(``combined_sims``, stop_categories ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``)``)`\
`#> # A tibble: 5 × 4`\
`#>   label                     rule_class               n percent`\
`#>   <chr>                     <chr>                <dbl>   <dbl>`\
`#> 1 Either boundary condition StoppingAny              4      40`\
`#> 2 Highest dose safe         StoppingSpecificDose     0       0`\
`#> 3 Lowest dose toxic         StoppingSpecificDose     4      40`\
`#> 4 No admissible dose        StoppingMissingDose      8      80`\
`#> 5 Maximum sample size       StoppingMinPatients      2      20`

Here “safe” means the posterior probability that the DLT probability at
80 lies in \[0, 0.3\] is at least 0.8; “toxic” uses \[0.3, 1\] at dose
10. Neither rule requires patients to have been treated at that dose.
The simulations above use an illustrative uniformly toxic truth. A
missing-dose rule also stops the trial if the next-dose rule finds no
admissible dose; the maximum sample size limits trial length.

The stop report retains the labelled composite and its component
activations at termination. `StoppingAny` is true when any child is
true; `StoppingAll` is true only when all children are true. A child of
an AND rule can therefore be reported as active even when that composite
is false. These percentages are not mutually exclusive termination
causes and need not sum to 100%.

The default
[`report_stop_reasons()`](https://docs.crmpack.org/reference/report_simulations.md)
categories put `StoppingSpecificDose` and composite rules in “Other”:
their classes alone cannot identify toxicity. Map the labels explicitly
to distinguish the two boundary conditions:

\
`combined_categories`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`  Toxicity ``=`` ``"Lowest dose toxic"``,`\
``   `Highest dose safe`  ```=`` ``"Highest dose safe"``,`\
``   `Max patients`  ```=`` ``"Maximum sample size"`\
`)`\
[`report_stop_reasons`](https://docs.crmpack.org/reference/report_simulations.md)`(``combined_sims``, stop_categories ``=`` ``combined_categories``)`\
`#> # A tibble: 5 × 4`\
`#>   label                     rule_class               n percent`\
`#>   <chr>                     <chr>                <dbl>   <dbl>`\
`#> 1 Toxicity                  StoppingSpecificDose     4      40`\
`#> 2 Highest dose safe         StoppingSpecificDose     0       0`\
`#> 3 Max patients              StoppingMinPatients      2      20`\
`#> 4 Either boundary condition StoppingAny              4      40`\
`#> 5 No admissible dose        StoppingMissingDose      8      80`

Unmapped labelled composites remain as additional rows. A category
containing several labels counts trials where **any** mapped rule fired,
once per trial; it does not implement an AND condition. To report an AND
condition, label the `StoppingAll` composite and map that composite’s
label instead. For operating-characteristics tables, pass the same
mapping to
`SimulationsSummaryList(list(combined_sims), target = c(0.2, 0.3), stop_categories = combined_categories)`
and use `prop_stop_by_label` in
[`report_oc_overview()`](https://docs.crmpack.org/reference/report_oc_overview.md).
The `prop_stop_tox` statistic uses the “Toxicity” category, so map only
the toxic boundary condition there.

## Reporting a rule-based 3+3 design

Simulation reporting also works with single-agent binary-toxicity
rule-based designs. This example runs the built-in
`ThreePlusThreeDesign` under two true toxicity profiles, without a model
or MCMC. The target interval is used to classify final dose
recommendations for reporting; it does not change the 3+3 decision
rules. The small simulation count is illustrative.

\
`design_3plus3`` ``<-`` `[`ThreePlusThreeDesign`](https://docs.crmpack.org/reference/RuleDesign-class.md)`(``doseGrid ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``10``, ``20``, ``40``, ``80``)``)`\
`truths_3plus3`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`  ``"Lower toxicity"`` ``=`` ``function``(``dose``)`` ``dose`` ``/`` ``200``,`\
`  ``"Higher toxicity"`` ``=`` ``function``(``dose``)`` ``dose`` ``/`` ``100`\
`)`\
`sims_3plus3`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``truths_3plus3``, ``function``(``truth_fun``)`` ``{`\
`  `[`simulate`](https://rdrr.io/r/stats/simulate.html)`(`\
`    ``design_3plus3``,`\
`    truth ``=`` ``truth_fun``,`\
`    nsim ``=`` ``100L``,`\
`    seed ``=`` ``966``,`\
`    parallel ``=`` ``FALSE`\
`  ``)`\
`}``)`\
`oc_3plus3`` ``<-`` `[`SimulationsSummaryList`](https://docs.crmpack.org/reference/SimulationsSummaryList-class.md)`(``sims_3plus3``, target ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.20``, ``0.35``)``)`

The overview can summarize patients, DLTs and the accuracy of the final
dose recommendation. The per-dose table shows allocation, DLTs,
selection percentages and the true toxicity probabilities, including
doses not visited in a trial.

\
`overview_3plus3`` ``<-`` `[`report_oc_overview`](https://docs.crmpack.org/reference/report_oc_overview.md)`(`\
`  ``oc_3plus3``,`\
`  stats ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``"n_pat_mean_sd"``,`\
`    ``"n_dlt_mean_sd"``,`\
`    ``"prop_mtd_correct"``,`\
`    ``"prop_mtd_none"`\
`  ``)``,`\
`  title ``=`` ``"3+3 operating characteristics"`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``overview_3plus3``, format ``=`` ``report_format``)`

| 3+3 operating characteristics |                |                 |
|-------------------------------|----------------|-----------------|
| Statistic                     | Lower toxicity | Higher toxicity |
| Patients mean_sd              | 15.8 (3.5)     | 12.6 (3.8)      |
| DLTs mean_sd                  | 2.8 (1.0)      | 3.2 (1.2)       |
| MTD correct (%)               | 45.0           | 40.0            |
| MTD none (%)                  | 4.0            | 12.0            |

“MTD none (%)” in the overview above means no final MTD recommendation;
it is not an inferred toxicity stopping reason.

As one limitation, `RuleDesign` simulations do not currently record a
`stop_report`. Consequently,
[`report_stop_reasons()`](https://docs.crmpack.org/reference/report_simulations.md)
cannot provide a labelled stopping-rule breakdown, and the toxicity and
maximum-patient stopping statistics are unavailable (`NA`). We omit
those statistics below and hide the detail table’s STOP/MAX columns with
`stop_columns = FALSE`:

\
`detail_3plus3`` ``<-`` `[`report_oc_detail`](https://docs.crmpack.org/reference/report_oc_detail.md)`(`\
`  ``oc_3plus3``,`\
`  stop_columns ``=`` ``FALSE``,`\
`  title ``=`` ``"3+3 per-dose results"`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``detail_3plus3``, format ``=`` ``report_format``)`

| 3+3 per-dose results |       |       |       |       |      |
|----------------------|-------|-------|-------|-------|------|
|                      | 10    | 20    | 40    | 80    | SUM  |
| Lower toxicity       |       |       |       |       |      |
| DLTs at dose         | 0.2   | 0.3   | 1.1   | 1.1   | 2.8  |
| Patients at dose     | 3.6   | 4.5   | 4.8   | 2.9   | 15.8 |
| Dose selected:       | 5.0   | 34.0  | 45.0  | 12.0  | —    |
| True P(DLT):         | 0.050 | 0.100 | 0.200 | 0.400 | —    |
| Higher toxicity      |       |       |       |       |      |
| DLTs at dose         | 0.5   | 1.0   | 1.1   | 0.6   | 3.2  |
| Patients at dose     | 4.6   | 4.7   | 2.6   | 0.7   | 12.6 |
| Dose selected:       | 33.0  | 40.0  | 15.0  | 0.0   | —    |
| True P(DLT):         | 0.100 | 0.200 | 0.400 | 0.800 | —    |

Similarly, the plots below visualize the dose selection and patient
allocation across the simulated trials.

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``oc_3plus3``, type ``=`` ``"doseSelected"``)`

![plot of chunk
reporting-threeplus-selection](reporting-simulation-results-figures/reporting-threeplus-selection-1.svg)

plot of chunk reporting-threeplus-selection

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``oc_3plus3``, type ``=`` ``"nPatients"``)`

![plot of chunk
reporting-threeplus-patients](reporting-simulation-results-figures/reporting-threeplus-patients-1.svg)

plot of chunk reporting-threeplus-patients

These tables support the same rendering, transposition, pagination and
export functions as the CRM simulation tables.

Prior/posterior probability summaries require a model and samples and do
not apply to this 3+3 design. The
[`scenario()`](https://docs.crmpack.org/reference/scenario.md) workflow
used for hypothetical-data tables also has no `RuleDesign` method yet
(but this could be added if needed).

## Selective cell highlighting

Highlight target doses only in requested statistic sections. Here
dose-selection and patient-allocation cells use true target-dose
classifications; DLT cells instead highlight the largest mean within
each scenario. Other sections keep ordinary formatting. Extreme-value
rules compare the first unrounded numeric component (the mean in a
mean/SD cell) across rows within the same statistic and scenario,
including all ties. Layout changes do not change that comparison.

\
`highlighted_bayer`` ``<-`` `[`report_oc_overview_comprehensive`](https://docs.crmpack.org/reference/report_oc_overview_comprehensive.md)`(`\
`    ``bayer_oc``,`\
`    highlight ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`        dose_selection ``=`` ``"target_dose"``,`\
`        n_pat_per_dose ``=`` ``"target_dose"``,`\
`        n_dlt_per_dose ``=`` ``"highest"`\
`    ``)`\
`)`\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``highlighted_bayer``, format ``=`` ``report_format``)`

|  | T1 (First) | T2 (Early) | T3 (Late) | T4 (Last) | T5 (Safe) | T6 (Toxic) |
|----|----|----|----|----|----|----|
| Stop reason (%) |  |  |  |  |  |  |
| Lowest dose unsafe | 0.0 | 0.0 | 0.0 | 0.0 | 0.0 | 25.0 |
| No admissible dose | 66.7 | 75.0 | 0.0 | 25.0 | 0.0 | 83.3 |
| Maximum sample size | 33.3 | 33.3 | 100.0 | 75.0 | 100.0 | 16.7 |
| Dose selection (%) |  |  |  |  |  |  |
| None | 66.7 | 75.0 | 0.0 | 25.0 | 0.0 | 83.3 |
| 50 | 25.0 | 16.7 | 0.0 | 0.0 | 0.0 | 8.3 |
| 100 | 8.3 | 8.3 | 75.0 | 66.7 | 41.7 | 8.3 |
| 200 | 0.0 | 0.0 | 25.0 | 8.3 | 58.3 | 0.0 |
| 400 | 0.0 | 0.0 | 0.0 | 0.0 | 0.0 | 0.0 |
| Correct dose selected (%) |  |  |  |  |  |  |
| MTD correct (%) | 25.0 | 25.0 | 25.0 | 75.0 | 0.0 | 0.0 |
| Total patients |  |  |  |  |  |  |
| Mean (SD) | 9.0 (7.1) | 10.2 (6.5) | 18.0 (0.0) | 14.2 (6.8) | 18.0 (0.0) | 7.5 (5.9) |
| Min–max | \[3, 18\] | \[3, 18\] | \[18, 18\] | \[3, 18\] | \[18, 18\] | \[3, 18\] |
| 10th/90th percentiles | \[3.0, 18.0\] | \[3.3, 18.0\] | \[18.0, 18.0\] | \[3.0, 18.0\] | \[18.0, 18.0\] | \[3.0, 17.7\] |
| Patients above target |  |  |  |  |  |  |
| Mean (SD) | 3.0 (5.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 7.5 (5.9) |
| Min–max | \[0, 15\] | \[0, 0\] | \[0, 0\] | \[0, 0\] | \[0, 0\] | \[3, 18\] |
| 10th/90th percentiles | \[0.0, 8.7\] | \[0.0, 0.0\] | \[0.0, 0.0\] | \[0.0, 0.0\] | \[0.0, 0.0\] | \[3.0, 17.7\] |
| Duration proxy (escalation cohorts) |  |  |  |  |  |  |
| Mean (SD) | 3.0 (2.4) | 3.4 (2.2) | 6.0 (0.0) | 4.8 (2.3) | 6.0 (0.0) | 2.5 (2.0) |
| Min–max | \[1, 6\] | \[1, 6\] | \[6, 6\] | \[1, 6\] | \[6, 6\] | \[1, 6\] |
| 10th/90th percentiles | \[1.0, 6.0\] | \[1.1, 6.0\] | \[6.0, 6.0\] | \[1.0, 6.0\] | \[6.0, 6.0\] | \[1.0, 5.9\] |
| Patients per dose, mean (SD) |  |  |  |  |  |  |
| 50 | 6.0 (4.8) | 8.5 (5.6) | 3.0 (0.0) | 5.5 (2.8) | 3.2 (0.9) | 5.5 (3.3) |
| 100 | 2.5 (3.8) | 1.8 (4.3) | 11.5 (4.2) | 7.5 (5.0) | 8.5 (4.8) | 2.0 (4.5) |
| 200 | 0.5 (1.7) | 0.0 (0.0) | 3.5 (4.2) | 1.2 (3.0) | 6.2 (5.0) | 0.0 (0.0) |
| 400 | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) |
| DLTs per dose, mean (SD) |  |  |  |  |  |  |
| 50 | 1.8 (1.0) | 2.8 (1.6) | 0.0 (0.0) | 0.9 (0.8) | 0.1 (0.3) | 2.5 (1.2) |
| 100 | 1.1 (1.7) | 0.5 (1.0) | 2.1 (1.6) | 1.3 (1.8) | 0.5 (0.9) | 0.8 (1.4) |
| 200 | 0.2 (0.6) | 0.0 (0.0) | 1.0 (1.2) | 0.4 (1.0) | 0.9 (1.0) | 0.0 (0.0) |
| 400 | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) | 0.0 (0.0) |

For an interval target, all doses inside the inclusive target interval
are highlighted. All-safe scenarios have no target dose. All-toxic
scenarios highlight `None` in the selection section as the correct
no-recommendation decision, with no dose cells highlighted. For a single
target, the highest qualifying dose is highlighted, including the
highest dose in an all-safe scenario. Highlighting does not alter any
percentages or their denominators.

HTML/gt uses pale green shading and bold text by default. Pass
`highlight_style = list(fill = "#DDEEFF", bold = TRUE)` to
[`report_table()`](https://docs.crmpack.org/reference/report_table.md)
to change the appearance. Pipe markdown omits styling. The Word and
Excel export examples below preserve these highlights in editable table
cells.

## Inspect, paginate, and export

The default reporting return values are tibbles. OC cells retain their
numeric components in `value` and display text in `formatted`. They can
be inspected or post-processed without parsing rounded strings.

\
[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(``pmda``)``[``1``:``3``, `[`c`](https://rdrr.io/r/base/c.html)`(``"scenario"``, ``"stat"``, ``"value"``, ``"formatted"``)``]`\
`#>     scenario       stat value formatted`\
`#> 1 T1 (First) n_pat_mean     9       9.0`\
`#> 2 T2 (Early) n_pat_mean 10.25      10.2`\
`#> 3  T3 (Late) n_pat_mean    18      18.0`

Split wide tables while repeating identifiers. `max_cols` counts all
rendered columns, including identifier columns. `keep` names original
column keys. Pagination splits tables; physical page breaks depend on
the output document.

\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(`[`report_paginate`](https://docs.crmpack.org/reference/report_paginate.md)`(``pmda``, max_cols ``=`` ``4``)``, format ``=`` ``report_format``)`

[TABLE]

[TABLE]

\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(`\
`  `[`report_paginate`](https://docs.crmpack.org/reference/report_paginate.md)`(``merck``, max_cols ``=`` ``6``, keep ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"label"``, ``"SUM"``)``)``,`\
`  format ``=`` ``report_format`\
`)`

| Merck-style per-dose operating characteristics |  |  |  |  |
|----|----|----|----|----|
|  | 50 | 100 | 200 | SUM |
| T1 (First) |  |  |  |  |
| Patients with DLTs, mean (SD) | 1.8 (1.0) | 1.1 (1.7) | 0.2 (0.6) | 3.1 (1.7) |
| Patients, mean (SD) | 6.0 (4.8) | 2.5 (3.8) | 0.5 (1.7) | 9.0 (7.1) |
| Dose selected: | 25.0 | 8.3 | 0.0 | — |
| True P(DLT): | 0.300 | 0.450 | 0.500 | — |
| T2 (Early) |  |  |  |  |
| Patients with DLTs, mean (SD) | 2.8 (1.6) | 0.5 (1.0) | 0.0 (0.0) | 3.2 (1.8) |
| Patients, mean (SD) | 8.5 (5.6) | 1.8 (4.3) | 0.0 (0.0) | 10.2 (6.5) |
| Dose selected: | 16.7 | 8.3 | 0.0 | — |
| True P(DLT): | 0.250 | 0.300 | 0.450 | — |
| T3 (Late) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 2.1 (1.6) | 1.0 (1.2) | 3.1 (1.2) |
| Patients, mean (SD) | 3.0 (0.0) | 11.5 (4.2) | 3.5 (4.2) | 18.0 (0.0) |
| Dose selected: | 0.0 | 75.0 | 25.0 | — |
| True P(DLT): | 0.050 | 0.170 | 0.300 | — |
| T4 (Last) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.9 (0.8) | 1.3 (1.8) | 0.4 (1.0) | 2.7 (1.2) |
| Patients, mean (SD) | 5.5 (2.8) | 7.5 (5.0) | 1.2 (3.0) | 14.2 (6.8) |
| Dose selected: | 0.0 | 66.7 | 8.3 | — |
| True P(DLT): | 0.170 | 0.200 | 0.250 | — |
| T5 (Safe) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.1 (0.3) | 0.5 (0.9) | 0.9 (1.0) | 1.5 (1.1) |
| Patients, mean (SD) | 3.2 (0.9) | 8.5 (4.8) | 6.2 (5.0) | 18.0 (0.0) |
| Dose selected: | 0.0 | 41.7 | 58.3 | — |
| True P(DLT): | 0.040 | 0.060 | 0.080 | — |
| T6 (Toxic) |  |  |  |  |
| Patients with DLTs, mean (SD) | 2.5 (1.2) | 0.8 (1.4) | 0.0 (0.0) | 3.2 (1.4) |
| Patients, mean (SD) | 5.5 (3.3) | 2.0 (4.5) | 0.0 (0.0) | 7.5 (5.9) |
| Dose selected: | 8.3 | 8.3 | 0.0 | — |
| True P(DLT): | 0.450 | 0.500 | 0.550 | — |

| Merck-style per-dose operating characteristics |  |  |  |  |
|----|----|----|----|----|
|  | 400 | SUM | STOP | MAX |
| T1 (First) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 3.1 (1.7) | — | — |
| Patients, mean (SD) | 0.0 (0.0) | 9.0 (7.1) | — | — |
| Dose selected: | 0.0 | — | 0.0 | 33.3 |
| True P(DLT): | 0.550 | — | — | — |
| T2 (Early) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 3.2 (1.8) | — | — |
| Patients, mean (SD) | 0.0 (0.0) | 10.2 (6.5) | — | — |
| Dose selected: | 0.0 | — | 0.0 | 33.3 |
| True P(DLT): | 0.500 | — | — | — |
| T3 (Late) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 3.1 (1.2) | — | — |
| Patients, mean (SD) | 0.0 (0.0) | 18.0 (0.0) | — | — |
| Dose selected: | 0.0 | — | 0.0 | 100.0 |
| True P(DLT): | 0.450 | — | — | — |
| T4 (Last) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 2.7 (1.2) | — | — |
| Patients, mean (SD) | 0.0 (0.0) | 14.2 (6.8) | — | — |
| Dose selected: | 0.0 | — | 0.0 | 75.0 |
| True P(DLT): | 0.300 | — | — | — |
| T5 (Safe) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 1.5 (1.1) | — | — |
| Patients, mean (SD) | 0.0 (0.0) | 18.0 (0.0) | — | — |
| Dose selected: | 0.0 | — | 0.0 | 100.0 |
| True P(DLT): | 0.100 | — | — | — |
| T6 (Toxic) |  |  |  |  |
| Patients with DLTs, mean (SD) | 0.0 (0.0) | 3.2 (1.4) | — | — |
| Patients, mean (SD) | 0.0 (0.0) | 7.5 (5.9) | — | — |
| Dose selected: | 0.0 | — | 25.0 | 16.7 |
| True P(DLT): | 0.600 | — | — | — |

[`report_transpose()`](https://docs.crmpack.org/reference/report_transpose.md)
works on every reporting table type, independently of the rendering
engine. It transposes a flat display table, combines multiple row
identifiers with `/`, and retains the unrounded source. Transposing
twice returns that source unchanged. Row groups and spanners are
flattened in the transposed view. For paginated tables, transpose the
pages after splitting.

\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(`[`report_transpose`](https://docs.crmpack.org/reference/report_transpose.md)`(``prior_table``)``, format ``=`` ``report_format``)`

| Statistic   | 50    | 100   | 200   | 400   |
|-------------|-------|-------|-------|-------|
| \[0-0.2)    | 0.870 | 0.780 | 0.304 | 0.014 |
| \[0.2-0.35) | 0.062 | 0.096 | 0.320 | 0.036 |
| \[0.35-1\]  | 0.068 | 0.124 | 0.376 | 0.950 |
| Mean        | 0.075 | 0.128 | 0.319 | 0.743 |
| SD          | 0.143 | 0.177 | 0.186 | 0.217 |
| 2.5%        | 0.000 | 0.000 | 0.059 | 0.225 |
| 50%         | 0.008 | 0.048 | 0.279 | 0.786 |
| 97.5%       | 0.497 | 0.606 | 0.743 | 1.000 |

Bare reporting objects also render with
[`knit_print()`](https://docs.crmpack.org/reference/knit_print.md) in R
Markdown and Quarto. Use `format = "gt"` for HTML spanners and native
scenario row groups.

## Export tables to Word, Excel and HTML

Use
[`report_export()`](https://docs.crmpack.org/reference/report_export.md)
on the reporting object, before rendering it with
[`report_table()`](https://docs.crmpack.org/reference/report_table.md),
to create editable Word or Excel tables. Word requires the optional
`flextable` package; Excel requires `openxlsx2`. Install them separately
with `install.packages(c("flextable", "openxlsx2"))` if needed. These
examples are not evaluated automatically because they write files;
existing files at the chosen paths are overwritten.

\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(``pmda``, ``"overview.docx"``)`\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(``merck``, ``"detail.xlsx"``)`\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(``highlighted_bayer``, ``"highlighted-overview.docx"``)`\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(``highlighted_bayer``, ``"highlighted-overview.xlsx"``)`

The Office exports retain titles, display labels, formatted values and
the semantic highlights selected by `highlight`. Use `highlight_style`
to change the appearance. Export the same reporting object to HTML with
[`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html) when the
optional `gt` package is installed:

\
[`report_table`](https://docs.crmpack.org/reference/report_table.md)`(``highlighted_bayer``, format ``=`` ``"gt"``)`` ``|>`\
`    ``gt``::`[`gtsave`](https://gt.rstudio.com/reference/gtsave.html)`(``"highlighted-overview.html"``)`

Pass paginated reports directly to
[`report_export()`](https://docs.crmpack.org/reference/report_export.md):
each part becomes a table in one Word document or a worksheet in one
Excel workbook. Transposed reports are also supported, and highlights
follow their cells in both cases.

\
`pages`` ``<-`` `[`report_paginate`](https://docs.crmpack.org/reference/report_paginate.md)`(``highlighted_bayer``, max_cols ``=`` ``4``)`\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(``pages``, ``"overview-pages.docx"``)`\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(``pages``, ``"overview-pages.xlsx"``)`\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(`[`report_transpose`](https://docs.crmpack.org/reference/report_transpose.md)`(``highlighted_bayer``)``, ``"overview-transposed.xlsx"``)`

These exports use the flat display layout: row groups become identifier
columns, and native gt spanners and footnotes are not transferred.
Arbitrary styles added directly to a rendered gt table are not carried
over. Excel cells contain formatted display strings, including mean (SD)
and min–max summaries. Use the unrounded source values for calculations,
as shown below.

## Export reporting tables to Excel

Use
[`report_export()`](https://docs.crmpack.org/reference/report_export.md)
to collect different report types in one workbook. Each list element is
written to its own worksheet, named `Table 1`, `Table 2`, and so on.
Display options such as `digits` are passed to each table renderer; for
different options per table, export those tables separately.

\
[`report_export`](https://docs.crmpack.org/reference/report_export.md)`(`\
`    `[`list`](https://rdrr.io/r/base/list.html)`(``truths``, ``prior_table``, ``data_table``, ``highlighted_bayer``, ``bi``, ``pmda``, ``merck``)``,`\
`    ``"reporting-tables.xlsx"`\
`)`

### Unrounded numeric data for calculations

The presentation export above retains highlights and readable summaries.
For calculations in Excel, export the unrounded source data instead. The
following alternative uses the optional `writexl` and `tidyr` packages;
install them separately with `install.packages(c("writexl", "tidyr"))`
if needed. Prior summaries and `tidy(truths)` already have ordinary
numeric columns. OC reports store numeric components in a `value` list
column, which must be expanded before writing with writexl.
[`tidyr::unnest_longer()`](https://tidyr.tidyverse.org/reference/unnest_longer.html)
puts each component in its own row; `component` records component names
or positions. This handles mean/SD and ranges without parsing formatted
strings. This raw numeric export does not apply reporting highlights or
display formatting.

\
`writexl``::``write_xlsx``(`\
`  `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    Prior_numeric ``=`` `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(``prior_table``)``,`\
`    Scenarios_numeric ``=`` `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(`[`tidy`](https://docs.crmpack.org/reference/tidy.md)`(``truths``)``)``,`\
`    Overview_numeric ``=`` ``tidyr``::`[`unnest_longer`](https://tidyr.tidyverse.org/reference/unnest_longer.html)`(`\
`      `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(``pmda``)``,`\
`      col ``=`` ``value``,`\
`      indices_to ``=`` ``"component"`\
`    ``)``,`\
`    Detail_numeric ``=`` ``tidyr``::`[`unnest_longer`](https://tidyr.tidyverse.org/reference/unnest_longer.html)`(`\
`      `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(``merck``)``,`\
`      col ``=`` ``value``,`\
`      indices_to ``=`` ``"component"`\
`    ``)`\
`  ``)``,`\
`  path ``=`` ``"reporting-values.xlsx"`\
`)`
