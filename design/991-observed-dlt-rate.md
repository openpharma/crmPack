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
infrastructure. Extend the proposal with the explicit data-specific methods below;
do not let subclasses silently inherit the ordinary binary calculation.

## Additional data methods

Add explicit `maxDose()` methods for `DataDA`, `DataOrdinal`, `DataGrouped`,
and `DataCombo`. Share the threshold and per-dose counting logic through
roxygen-documented internal helpers, with data-specific preparation and return
shapes. The following semantics are proposed for discussion before implementation.

### Pending outcomes (`DataDA`)

Use evaluable outcomes: count a patient once a DLT has occurred (`y == 1`),
or once DLT-free follow-up has reached `Tmax` (`u >= Tmax`). Exclude pending
DLT-free patients from both numerator and denominator. Do not count their
current `y == 0` as a completed non-DLT, impute outcomes, or use fractional
follow-up weights for this observed-rate rule.

Determine the current dose from all enrolled eligible main-cohort patients,
before excluding pending outcomes. Thus a newly enrolled pending cohort sets
the reference dose, while only evaluable outcomes determine rates. Apply the
existing empty-denominator rule when no outcomes are evaluable: this increment
rule imposes no restriction. Pending-patient enrollment and minimum-follow-up
requirements must still be supplied by the design's other rules; illustrate
that interaction explicitly. Retain the backfill and lower-dose options.

### Ordinal outcomes (`DataOrdinal`)

Extend the constructor with `dlt_categories = NULL`. For ordinal data, require
an explicit, nonempty set of category names from `data@yCategories`, and
collapse membership in that set to a binary DLT indicator. This avoids assuming
that only the highest grade, or every nonzero grade, constitutes a DLT. Reject
unknown or duplicate names and selection of all categories. Validate category
names against the data at method invocation. For other data classes, reject a
non-NULL setting to catch accidental misuse.

Count all recorded ordinal outcomes in the denominator and otherwise apply
the single-agent calculation. Use the backfill metadata actually supported by
the class; do not invent a `backfilled` slot or remove observations implicitly.
Document the option as having no effect when no backfill metadata exists.
Include the category selection in `tidy()` and printed documentation.

### Grouped arms (`DataGrouped`)

Extend the constructor with `group = NULL`. Require `"mono"` or `"combo"`
when evaluating grouped data; reject a non-NULL group for other data classes.
Filter to that arm before determining its reference dose, checked doses, and
rates. Never pool outcomes between arms, even when numerical doses coincide.
Return a scalar cap for the selected arm, using the shared active dose grid.
An empty selected arm gives the usual unrestricted cap.

Use separate rule instances for arm-specific decisions. Document how the
calling design supplies the selected arm, and verify that its dose-selection
path applies the cap only to that arm. Include `group` in `tidy()`.

### Combinations (`DataCombo`)

Estimate rates at exact dose pairs, without pooling across either drug.
Determine the current pair from the latest non-backfill patient. With
`check_lower_doses = TRUE`, also check previously treated pairs that are
componentwise no higher than that pair; incomparable pairs are not lower.

Translate each threshold breach at a checked pair `d` into a componentwise
cap. An escalation-threshold breach permits only candidates with both doses
less than or equal to their respective components of `d` (the lower quadrant,
including its boundary). A maintenance-threshold breach requires both doses
to be strictly less than their respective components of `d`. Thus forced
de-escalation reduces both drugs; reducing only one drug is insufficient.
Pairs incomparable with `d` are excluded whenever a threshold is breached.

With `check_lower_doses = FALSE`, apply these restrictions at the current pair.
With `TRUE`, intersect the allowed sets from all checked pairs, retaining the
single-agent rule's decision that a lower-dose breach caps at that lower dose.
If either drug has no lower grid dose when forced de-escalation is triggered,
there is no admissible combination. With no threshold breach, this rule imposes
no restriction on candidate pairs.

Return the existing combination frontier: a two-column matrix with one row for
each first-drug grid value, in grid order, and the maximum allowed second-drug
dose in column two. Use `NA_real_` when a row has no admissible pair, consistent
with `IncrementsComboCartesian` and `IncrementsMin`. Verify that the allowed
pairs in each row form a prefix so the frontier represents them exactly.
With no reference pair or eligible observations, return an unrestricted frontier.
Do not implement this by applying binary rules to `singleDrugData()`, since
that would pool outcomes from distinct combinations.

### Study parts (`DataParts`)

Add an explicit `maxDose()` method that uses only observations whose `part`
matches `nextPart`, the part for which the next cohort is being selected.
Filter before determining the reference dose and calculating rates. Do not
accumulate outcomes across parts, even at identical doses. On entering a new
part with no observations, return the unrestricted cap under the usual
empty-data rule. Continue to enforce the part-specific escalation ladder
through the existing design rules.

### Mixture sharing (`DataMixture`)

Use only the trial patients stored in the inherited `Data` slots. Exclude
`xshare`, `yshare`, and `nObsshare` from both reference-dose selection and rate
calculation. The inherited binary `Data` method should provide this behavior;
verify it explicitly rather than duplicating the calculation in a new method.

### Dual endpoints (`DataDual`)

Use the inherited binary `Data` method, calculating observed DLT rates from
`y` and ignoring biomarker values in `w`. No separate method is needed: the
additional endpoint does not change the toxicity counting or reference dose.
Verify inherited dispatch and equivalence to the corresponding `Data` object.

`HierarchicalData` support is outside the scope of this proposal.

## Validation and decisions

Tests should cover `0/3`, `1/3`, `2/6`, and `2/3`; cumulative cohorts and
revisits; lower-dose checks without pooling; both backfill settings; empty
data; placebo; and `IncrementsMin` composition. Include a simulation check
where the last appended patient is backfilled at a lower dose.

Additional tests belong in the existing source-corresponding rule test files:

- Pending outcomes: early DLTs, completed non-DLTs, partially followed patients,
  all-pending data, and a pending current cohort above completed lower cohorts.
- Ordinal outcomes: explicit multi-grade DLT definitions, category validation,
  binary equivalence after collapse, and placebo handling.
- Grouped arms: conflicting rates at the same dose, interleaved enrollment,
  arm-specific reference doses, and an empty selected arm.
- Combinations: repeated exact pairs, incomparable pairs, both threshold
  boundaries, exclusion of incomparable pairs after a breach, lower-pair checks,
  backfill, empty frontier rows, no admissible pair when either drug cannot be
  reduced, and `IncrementsMin` composition. Verify that an escalation breach
  permits equality in either component and that forced de-escalation requires
  strict decreases in both components. Check frontier membership against
  direct candidate-by-candidate exclusions.
- Study parts: conflicting rates at identical doses in different parts,
  reference-dose selection within `nextPart`, and entry into an empty new part.
- Mixture sharing: changing shared observations must not change the cap.
- Dual endpoints: changing `w` must not change the cap; verify equivalence to
  binary `Data` and inherited method dispatch for both `DataDual` and
  `DataMixture`.
- Explicit method dispatch for every supported class, constructor/`tidy()`
  coverage for the new options, and examples of each calling design's use.

Decisions to settle: 

- keep optional forced de-escalation in the first version?
  Answer: yes

- Include backfill by default as proposed? 
  Answer: yes

- Should a lower-dose threshold breach cap at that lower dose, as proposed, or only prohibit escalation above the current dose?
  Answer: cap at that lower dose
