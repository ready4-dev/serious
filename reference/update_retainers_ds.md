# Update retainers dataset

update_retainers_ds() is an Update function that edits an object, while
preserving core object attributes. Specifically, this function
implements an algorithm to update retainers dataset. The function
returns Retainers (a tibble).

## Usage

``` r
update_retainers_ds(
  retainers_tb,
  cost_var_1L_chr = "Retainer amount",
  date_var_1L_chr = "Retainer date",
  end_date_dtm = NULL,
  price_indices_dbl = numeric(0),
  price_ref_1L_int = 1L,
  time_var_1L_chr = "FiscalYear"
)
```

## Arguments

- retainers_tb:

  Retainers (a tibble)

- cost_var_1L_chr:

  Cost variable (a character vector of length one), Default: 'Retainer
  amount'

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Retainer
  date'

- end_date_dtm:

  End date (a date vector), Default: NULL

- price_indices_dbl:

  Price indices (a double vector), Default: numeric(0)

- price_ref_1L_int:

  Price reference (an integer vector of length one), Default: 1

- time_var_1L_chr:

  Time variable (a character vector of length one), Default:
  'FiscalYear'

## Value

Retainers (a tibble)
