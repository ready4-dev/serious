# Make service summary

make_service_summary() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make service
summary. The function returns Data (an output object of multiple
potential types).

## Usage

``` r
make_service_summary(
  data_xx,
  active_base_1L_chr = "Active",
  max_periods_1L_int = integer(0),
  metrics_chr = character(0),
  metric_var_1L_chr = "Appointments",
  missing_val_1L_dbl = 0,
  patterns_ls = NULL,
  period_ctg_1L_chr = "Temporal",
  period_var_1L_chr = "Period",
  prefix_1L_chr = "",
  service_var_1L_chr = "Service",
  summary_fn = sum,
  tenure_var_1L_chr = "Tenure",
  uid_1L_chr = "UID",
  update_desc_1L_lgl = TRUE,
  var_ctg_chr = "Summary"
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- active_base_1L_chr:

  Active base (a character vector of length one), Default: 'Active'

- max_periods_1L_int:

  Maximum periods (an integer vector of length one), Default: integer(0)

- metrics_chr:

  Metrics (a character vector), Default: character(0)

- metric_var_1L_chr:

  Metric variable (a character vector of length one), Default:
  'Appointments'

- missing_val_1L_dbl:

  Missing value (a double vector of length one), Default: 0

- patterns_ls:

  Patterns (a list), Default: NULL

- period_ctg_1L_chr:

  Period category (a character vector of length one), Default:
  'Temporal'

- period_var_1L_chr:

  Period variable (a character vector of length one), Default: 'Period'

- prefix_1L_chr:

  Prefix (a character vector of length one), Default: ”

- service_var_1L_chr:

  Service variable (a character vector of length one), Default:
  'Service'

- summary_fn:

  Summary (a function), Default: sum

- tenure_var_1L_chr:

  Tenure variable (a character vector of length one), Default: 'Tenure'

- uid_1L_chr:

  Unique identifier (a character vector of length one), Default: 'UID'

- update_desc_1L_lgl:

  Update description (a logical vector of length one), Default: TRUE

- var_ctg_chr:

  Variable category (a character vector), Default: 'Summary'

## Value

Data (an output object of multiple potential types)
