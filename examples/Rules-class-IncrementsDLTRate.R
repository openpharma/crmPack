# Prohibit escalation at an observed DLT rate of at least one third.
my_increments <- IncrementsDLTRate()

# Also force de-escalation at two thirds, checking each previously treated
# lower dose as well as the current dose, including backfill patients.
my_increments <- IncrementsDLTRate(
  maintenance_threshold = 2 / 3,
  check_lower_doses = TRUE
)

# Combine with a rule limiting escalation to one grid level.
my_increments <- IncrementsMin(list(
  my_increments,
  IncrementsDoseLevels(levels = 1L)
))
