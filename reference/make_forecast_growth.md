# Make forecast growth

make_forecast_growth() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make forecast
growth. The function returns Forecasts (a tibble).

## Usage

``` r
make_forecast_growth(
  forecasts_tb,
  add_to_reference_1L_chr = character(0),
  group_by_1L_chr = character(0),
  pooled_mdl_1L_chr = "Pooled",
  reference_1L_chr = character(0),
  reference_1L_dbl = numeric(0),
  tfmn_fn = scales::percent
)
```

## Arguments

- forecasts_tb:

  Forecasts (a tibble)

- add_to_reference_1L_chr:

  Add to reference (a character vector of length one), Default:
  character(0)

- group_by_1L_chr:

  Group by (a character vector of length one), Default: character(0)

- pooled_mdl_1L_chr:

  Pooled model (a character vector of length one), Default: 'Pooled'

- reference_1L_chr:

  Reference (a character vector of length one), Default: character(0)

- reference_1L_dbl:

  Reference (a double vector of length one), Default: numeric(0)

- tfmn_fn:

  Transformation (a function), Default: scales::percent

## Value

Forecasts (a tibble)
