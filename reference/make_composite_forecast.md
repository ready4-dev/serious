# Make composite forecast

make_composite_forecast() is a Make function that creates a new R
object. Specifically, this function implements an algorithm to make
composite forecast. The function returns Forecasts (a tibble).

## Usage

``` r
make_composite_forecast(
  forecasts_tb,
  check_1L_lgl = F,
  group_by_1L_chr = character(0),
  unweighted_chr = character(0),
  weights_dbl = numeric(0)
)
```

## Arguments

- forecasts_tb:

  Forecasts (a tibble)

- check_1L_lgl:

  Check (a logical vector of length one), Default: F

- group_by_1L_chr:

  Group by (a character vector of length one), Default: character(0)

- unweighted_chr:

  Unweighted (a character vector), Default: character(0)

- weights_dbl:

  Weights (a double vector), Default: numeric(0)

## Value

Forecasts (a tibble)
