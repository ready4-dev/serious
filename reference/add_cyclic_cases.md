# Add cyclic cases

add_cyclic_cases() is an Add function that updates an object by adding
new values to new or empty fields. Specifically, this function
implements an algorithm to add cyclic cases. The function returns Data
(a tibble).

## Usage

``` r
add_cyclic_cases(
  data_tb,
  arrange_by_1L_chr = character(0),
  cycle_1L_chr = c("years", "days", "weeks"),
  date_var_1L_chr = "Date",
  date_tfmn_fn = lubridate::ymd,
  end_date_dtm = NULL,
  new_zeros_chr = character(0)
)
```

## Arguments

- data_tb:

  Data (a tibble)

- arrange_by_1L_chr:

  Arrange by (a character vector of length one), Default: character(0)

- cycle_1L_chr:

  Cycle (a character vector of length one), Default: c("years", "days",
  "weeks")

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Date'

- date_tfmn_fn:

  Date transformation (a function), Default: lubridate::ymd

- end_date_dtm:

  End date (a date vector), Default: NULL

- new_zeros_chr:

  New zeros (a character vector), Default: character(0)

## Value

Data (a tibble)
