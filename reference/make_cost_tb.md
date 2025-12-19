# Make cost tibble

make_cost_tb() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make cost tibble.
The function returns Cost (a tibble).

## Usage

``` r
make_cost_tb(
  data_tsb,
  cost_1L_chr = "Cost",
  frequency_1L_chr = c("daily", "weekly", "monthly", "quarterly", "yearly", "fiscal"),
  group_by_chr = character(0),
  group_fn = sum,
  metrics_chr = make_metric_vars(),
  temporal_vars_chr = make_temporal_vars(),
  unit_1L_chr = character(0),
  unit_cost_1L_chr = "UnitCost"
)
```

## Arguments

- data_tsb:

  Data (a tsibble)

- cost_1L_chr:

  Cost (a character vector of length one), Default: 'Cost'

- frequency_1L_chr:

  Frequency (a character vector of length one), Default: c("daily",
  "weekly", "monthly", "quarterly", "yearly", "fiscal")

- group_by_chr:

  Group by (a character vector), Default: character(0)

- group_fn:

  Group (a function), Default: sum

- metrics_chr:

  Metrics (a character vector), Default: make_metric_vars()

- temporal_vars_chr:

  Temporal variables (a character vector), Default: make_temporal_vars()

- unit_1L_chr:

  Unit (a character vector of length one), Default: character(0)

- unit_cost_1L_chr:

  Unit cost (a character vector of length one), Default: 'UnitCost'

## Value

Cost (a tibble)
