# Function to return hazard ratios from a SEQuential object

Function to return hazard ratios from a SEQuential object

## Usage

``` r
hazard_ratio(object)
```

## Arguments

- object:

  SEQoutput object

## Value

A named vector of the hazard ratio and its CI, or a named list of these
when subgroups are specified. With a competing event, a matrix with a
row for the Fine-Gray (subdistribution) and the cause-specific hazard
ratio
