# Set aliased (NA) coefficients of a rank-deficient fit to zero

fastglm \>= 0.1.3 and parglm report the coefficients of aliased columns
as `NA`; as a zero they drop out of predictions and warm starts

## Usage

``` r
alias_to_zero(coefs)
```

## Arguments

- coefs:

  coefficient vector
