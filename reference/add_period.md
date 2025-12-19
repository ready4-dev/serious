# Add period

add_period() is an Add function that updates an object by adding new
values to new or empty fields. Specifically, this function implements an
algorithm to add period. The function returns Data (an output object of
multiple potential types).

## Usage

``` r
add_period(
  data_xx,
  period_ctg_1L_chr = "Temporal",
  period_var_1L_chr = "Period",
  tenure_var_1L_chr = "Tenure"
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- period_ctg_1L_chr:

  Period category (a character vector of length one), Default:
  'Temporal'

- period_var_1L_chr:

  Period variable (a character vector of length one), Default: 'Period'

- tenure_var_1L_chr:

  Tenure variable (a character vector of length one), Default: 'Tenure'

## Value

Data (an output object of multiple potential types)
