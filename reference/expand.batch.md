# Expands one batch of IDs

Expands one batch of IDs

## Usage

``` r
expand.batch(DT, starts, followup.first, vars.time, vars.base, vars.sq, params)
```

## Arguments

- DT:

  Rows of the person-period data for the batch's IDs

- starts:

  The batch's trial starts, with the number of follow-up rows of each in
  `n`

- followup.first:

  First follow-up time kept

- vars.time, vars.base, vars.sq:

  Time-varying, baseline and squared variables

- params:

  SEQparams object built in the SEQuential function

## Value

A list of the expanded rows, `out`, and their number before any
method-specific reduction, `n_filtered`
