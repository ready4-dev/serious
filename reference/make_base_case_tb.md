# Make base case tibble

make_base_case_tb() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make base case
tibble. The function returns Base case (a tibble).

## Usage

``` r
make_base_case_tb(
  forecast_tb,
  add_ls = NULL,
  scenario_1L_chr = "Base case",
  use_1L_chr = "Mean"
)
```

## Arguments

- forecast_tb:

  Forecast (a tibble)

- add_ls:

  Add (a list), Default: NULL

- scenario_1L_chr:

  Scenario (a character vector of length one), Default: 'Base case'

- use_1L_chr:

  Use (a character vector of length one), Default: 'Mean'

## Value

Base case (a tibble)
