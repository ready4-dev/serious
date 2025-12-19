# Make retainers

make_retainers() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make retainers.
The function returns Data (an output object of multiple potential
types).

## Usage

``` r
make_retainers(
  retainers_tb,
  as_tsibble_1L_lgl = FALSE,
  censor_1L_lgl = FALSE,
  cumulatives_1L_lgl = FALSE,
  cost_var_1L_chr = "Retainer amount",
  data_tb = NULL,
  date_var_1L_chr = "Retainer date",
  default_1L_dbl = numeric(0),
  dyad_1L_lgl = FALSE,
  end_date_dtm = NULL,
  fill_gaps_1L_lgl = FALSE,
  fiscal_start_1L_int = 7L,
  index_1L_chr = "Date",
  offset_1L_int = integer(0),
  price_indices_dbl = numeric(0),
  price_ref_1L_int = 1L,
  provider_id_1L_chr = "ProviderID",
  start_date_dtm = NULL,
  time_var_1L_chr = "FiscalYear",
  unit_1L_chr = "days"
)
```

## Arguments

- retainers_tb:

  Retainers (a tibble)

- as_tsibble_1L_lgl:

  As tsibble (a logical vector of length one), Default: FALSE

- censor_1L_lgl:

  Censor (a logical vector of length one), Default: FALSE

- cumulatives_1L_lgl:

  Cumulatives (a logical vector of length one), Default: FALSE

- cost_var_1L_chr:

  Cost variable (a character vector of length one), Default: 'Retainer
  amount'

- data_tb:

  Data (a tibble), Default: NULL

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Retainer
  date'

- default_1L_dbl:

  Default (a double vector of length one), Default: numeric(0)

- dyad_1L_lgl:

  Dyad (a logical vector of length one), Default: FALSE

- end_date_dtm:

  End date (a date vector), Default: NULL

- fill_gaps_1L_lgl:

  Fill gaps (a logical vector of length one), Default: FALSE

- fiscal_start_1L_int:

  Fiscal start (an integer vector of length one), Default: 7

- index_1L_chr:

  Index (a character vector of length one), Default: 'Date'

- offset_1L_int:

  Offset (an integer vector of length one), Default: integer(0)

- price_indices_dbl:

  Price indices (a double vector), Default: numeric(0)

- price_ref_1L_int:

  Price reference (an integer vector of length one), Default: 1

- provider_id_1L_chr:

  Provider identity (a character vector of length one), Default:
  'ProviderID'

- start_date_dtm:

  Start date (a date vector), Default: NULL

- time_var_1L_chr:

  Time variable (a character vector of length one), Default:
  'FiscalYear'

- unit_1L_chr:

  Unit (a character vector of length one), Default: 'days'

## Value

Data (an output object of multiple potential types)
