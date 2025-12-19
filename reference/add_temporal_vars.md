# Add temporal variables

add_temporal_vars() is an Add function that updates an object by adding
new values to new or empty fields. Specifically, this function
implements an algorithm to add temporal variables. The function returns
Data (a tibble).

## Usage

``` r
add_temporal_vars(
  data_tb,
  date_var_1L_chr = "Date",
  fiscal_start_1L_int = 7L,
  temporal_vars_chr = make_temporal_vars()
)
```

## Arguments

- data_tb:

  Data (a tibble)

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Date'

- fiscal_start_1L_int:

  Fiscal start (an integer vector of length one), Default: 7

- temporal_vars_chr:

  Temporal variables (a character vector), Default: make_temporal_vars()

## Value

Data (a tibble)
