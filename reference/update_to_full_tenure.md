# Update to full tenure

update_to_full_tenure() is an Update function that edits an object,
while preserving core object attributes. Specifically, this function
implements an algorithm to update to full tenure. The function returns
Data (a tibble).

## Usage

``` r
update_to_full_tenure(
  data_tb,
  date_var_1L_chr = "Date",
  drop_derived_1L_lgl = TRUE,
  end_date_dtm = NULL,
  start_date_dtm = NULL,
  tenure_var_1L_chr = "Tenure",
  uid_var_1L_chr = "UID",
  unit_1L_chr = "year"
)
```

## Arguments

- data_tb:

  Data (a tibble)

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Date'

- drop_derived_1L_lgl:

  Drop derived (a logical vector of length one), Default: TRUE

- end_date_dtm:

  End date (a date vector), Default: NULL

- start_date_dtm:

  Start date (a date vector), Default: NULL

- tenure_var_1L_chr:

  Tenure variable (a character vector of length one), Default: 'Tenure'

- uid_var_1L_chr:

  Unique identifier variable (a character vector of length one),
  Default: 'UID'

- unit_1L_chr:

  Unit (a character vector of length one), Default: 'year'

## Value

Data (a tibble)
