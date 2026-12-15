# Hazards of the outcome and competing event from two baseline-category logits

Softmax over none / outcome / competing event, shifted by the largest
logit to avoid overflow

## Usage

``` r
softmax_hazards(eta_y, eta_d)
```

## Arguments

- eta_y, eta_d:

  linear predictors of the outcome and competing event logits
