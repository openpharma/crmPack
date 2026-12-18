# Extract the Child Rules of a Stopping Rule

Extract the Child Rules of a Stopping Rule

## Usage

``` r
h_stop_rule_children(stopping)
```

## Arguments

- stopping:

  a stopping rule or `NULL`. Wrappers with a `rule` slot are unwrapped
  before extracting their `stop_list`.

## Value

A list of child rules, or an empty list for a leaf or unknown rule.
