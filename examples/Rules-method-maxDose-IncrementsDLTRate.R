my_data <- Data(
  x = c(1, 1, 1, 3, 3, 3, 1, 1, 1),
  y = c(0, 0, 0, 0, 1, 0, 1, 1, 0),
  ID = 1:9,
  cohort = rep(1:3, each = 3),
  doseGrid = c(1, 3, 6, 10),
  backfilled = rep(c(FALSE, FALSE, TRUE), each = 3)
)

# The current main-cohort dose is 3, although the last patients received 1.
# Its DLT rate is 1/3, so escalation above 3 is prohibited.
maxDose(IncrementsDLTRate(), my_data)

# Checking lower doses too caps at 1: its rate including backfill is 2/6.
maxDose(IncrementsDLTRate(check_lower_doses = TRUE), my_data)

# Excluding backfill removes that lower-dose restriction: the cap is 3.
maxDose(
  IncrementsDLTRate(check_lower_doses = TRUE, include_backfill = FALSE),
  my_data
)

# This rule controls the main-cohort dose cap. Opening and recruitment of
# backfill cohorts are controlled separately by the design's Backfill rules.
