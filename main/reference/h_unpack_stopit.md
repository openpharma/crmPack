# Flatten a Stopping Result into a Named Logical Report

Flatten a Stopping Result into a Named Logical Report

## Usage

``` r
h_unpack_stopit(stopit_tree, stopping = NULL)
```

## Arguments

- stopit_tree:

  result returned by
  [`stopTrial()`](https://docs.crmpack.org/reference/stopTrial.md).

- stopping:

  optional stopping rule used to produce the result.

## Value

A named logical vector in parent-before-children order. When `stopping`
is supplied, its `stopping_classes` attribute records the class for each
entry.
