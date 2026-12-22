# Proposal: increment limits from observed DLT rates

Draft for discussion, addressing [#991](https://github.com/openpharma/crmPack/issues/991).
Starting point: `/Users/daniel/Downloads/forDimitris.R` (`IncrementsRatesDLT`).

## Proposed interface

Add an `Increments` subclass with a constructor shaped as:

```r
IncrementsDLTRate(
  escalation_threshold = 1 / 3,
  maintenance_threshold = NULL,
  check_lower_doses = FALSE,
  include_backfill = TRUE
)
```

The default meets the issue's request: prohibit escalation when the observed
DLT rate at the current dose is at least one third. Use `1 / 3` explicitly;
`0.33` describes a slightly different threshold.

The optional `maintenance_threshold` preserves the old rule's ability to force
de-escalation (e.g. `2 / 3`). `NULL` disables that additional restriction.
Validate finite thresholds in `(0, 1]`, with maintenance at least escalation
when supplied, and scalar logical options.

## Calculation

Define the **current dose** as the dose of the most recently recorded
non-backfill, non-placebo patient. Determine this before applying
`include_backfill`: that option changes rate estimation, not the reference dose.

For each checked dose, calculate DLTs / patients from all eligible observations
at that dose, including earlier cohorts and revisits. With
`check_lower_doses = FALSE`, check only the current dose; with `TRUE`, check
the current dose and all previously treated lower active dose levels. Calculate
rates separately, without pooling across doses or checking higher historical
doses. Exclude backfill observations when `include_backfill = FALSE`.

For each checked dose `d`, return a cap as follows:

| Observed rate | Maximum permitted dose |
| --- | --- |
| At least the maintenance threshold, if enabled | Active grid dose immediately below `d` |
| Otherwise, at least the escalation threshold | `d` |
| Otherwise | Maximum grid dose |

Take the minimum cap across checked doses. Equality triggers the restriction.
If forced de-escalation leaves no active dose, return `-Inf`; verify that dose
selection and stopping handle this as no admissible active dose, including
designs with placebo. Never select placebo as the lower active dose.

Skip doses with no eligible observations. With no observations or no eligible
main-cohort reference dose, return the maximum grid dose (no restriction from
this rule). The caller still supplies the starting dose.

## Integration and backfill

Implement `maxDose(increments, data)` for ordinary single-agent binary `Data`
and combine with other limits using the existing `IncrementsMin` class.
`IncrementsRelativeDLTCurrent` counts DLTs in the last cohort, so it does not
provide this cumulative per-dose rate rule.

In `simulate(Design)`, backfill enrollment occurs before `maxDose()`. Unlike
the old implementation's `data@x[data@nObs]`, the reference-dose definition
above therefore remains stable when lower-dose backfill patients are appended.
Their outcomes can still tighten the cap when included and their dose is checked.
This rule constrains main-cohort dose selection; backfill enrollment remains
controlled by the existing backfill rules. Check that distinction in an example.

Follow existing class, validity, constructor, `maxDose()`, and `tidy()` patterns;
provide roxygen documentation for every new function and reuse existing
infrastructure. Ordinal, combination, and pending-outcome data need separate
semantics and are outside this initial proposal.

## Validation and decisions

Tests should cover `0/3`, `1/3`, `2/6`, and `2/3`; cumulative cohorts and
revisits; lower-dose checks without pooling; both backfill settings; empty
data; placebo; and `IncrementsMin` composition. Include a simulation check
where the last appended patient is backfilled at a lower dose.

Decisions to settle: 

- keep optional forced de-escalation in the first version?
  Answer: yes

- Include backfill by default as proposed? 
  Answer: yes

- Should a lower-dose threshold breach cap at that lower dose, as proposed, or only prohibit escalation above the current dose?
  Answer: cap at that lower dose
