# Make forecast cost tibble

make_forecast_cost_tb() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make forecast
cost tibble. The function returns Forecast cost (a tibble).

## Usage

``` r
make_forecast_cost_tb(
  fabels_ls,
  unit_cost_1L_dbl,
  fixed_cost_1L_dbl = 0,
  what_1L_chr = "Appointments"
)
```

## Arguments

- fabels_ls:

  Fabels (a list)

- unit_cost_1L_dbl:

  Unit cost (a double vector of length one)

- fixed_cost_1L_dbl:

  Fixed cost (a double vector of length one), Default: 0

- what_1L_chr:

  What (a character vector of length one), Default: 'Appointments'

## Value

Forecast cost (a tibble)
