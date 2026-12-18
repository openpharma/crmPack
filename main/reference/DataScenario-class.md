# Evaluated Hypothetical Data Scenario

Returned by
[`scenario()`](https://docs.crmpack.org/reference/scenario.md). Decision
slots are lists indexed by arm, using `"overall"` for a non-hierarchical
result. Rule-specific contents are retained.

## Usage

``` r
.DefaultDataScenario()
```

## Slots

- `data`:

  Evaluated data.

- `samples`:

  Posterior samples compatible with the data.

- `fit`:

  Per-arm posterior fits.

- `dose_limit`:

  Per-arm increment limits.

- `next_best`:

  Per-arm complete rule results, or NULL for unevaluated arms.

- `next_dose`:

  Per-arm proposed doses.

- `cohort_size`:

  Per-arm active cohort sizes.

- `placebo_cohort_size`:

  Per-arm placebo cohort sizes, or NULL.

- `stop`:

  Per-arm stop decisions.

- `stop_report`:

  Per-arm stopping rule results.

- `stop_reason`:

  Per-arm stopping messages.

## Note

Typically, end users will not use `.DefaultDataScenario()` directly.
