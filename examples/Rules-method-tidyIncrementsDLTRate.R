# A disabled maintenance threshold is represented by NA in the tidy table.
tidy(IncrementsDLTRate())
tidy(IncrementsDLTRate(maintenance_threshold = 2 / 3))
