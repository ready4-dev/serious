# Get performance

get_performance() is a Get function that extracts data from an object.
Specifically, this function implements an algorithm to get performance.
The function returns Performance (a tibble).

## Usage

``` r
get_performance(
  ts_mdls_ls,
  data_xx,
  metric_1L_chr,
  rank_by_int = integer(0),
  statistics_chr = c("RMSE", "MAE", "MPE", "MAPE"),
  type_1L_chr = c("accuracy", "report")
)
```

## Arguments

- ts_mdls_ls:

  Time series models (a list)

- data_xx:

  Data (an output object of multiple potential types)

- metric_1L_chr:

  Metric (a character vector of length one)

- rank_by_int:

  Rank by (an integer vector), Default: integer(0)

- statistics_chr:

  Statistics (a character vector), Default: c("RMSE", "MAE", "MPE",
  "MAPE")

- type_1L_chr:

  Type (a character vector of length one), Default: c("accuracy",
  "report")

## Value

Performance (a tibble)
