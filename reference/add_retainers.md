# Add retainers

add_retainers() is an Add function that updates an object by adding new
values to new or empty fields. Specifically, this function implements an
algorithm to add retainers. The function is called for its side effects
and does not return a value.

## Usage

``` r
add_retainers(
  data_tb,
  datasets_ls,
  cost_var_1L_chr = "Retainer amount",
  date_var_1L_chr = "Retainer date"
)
```

## Arguments

- data_tb:

  Data (a tibble)

- datasets_ls:

  Datasets (a list)

- cost_var_1L_chr:

  Cost variable (a character vector of length one), Default: 'Retainer
  amount'

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Retainer
  date'

## Value

No return value, called for side effects.
