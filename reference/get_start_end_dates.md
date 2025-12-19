# Get start end dates

get_start_end_dates() is a Get function that extracts data from an
object. Specifically, this function implements an algorithm to get start
end dates. The function returns Date (a date vector).

## Usage

``` r
get_start_end_dates(
  financial_yrs_chr,
  months_chr,
  multiple_pfx_1L_chr = "FYS",
  yr_pfx_1L_chr = "20",
  yr_two_months_chr = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"),
  what_1L_chr = c("start", "end")
)
```

## Arguments

- financial_yrs_chr:

  Financial years (a character vector)

- months_chr:

  Months (a character vector)

- multiple_pfx_1L_chr:

  Multiple prefix (a character vector of length one), Default: 'FYS'

- yr_pfx_1L_chr:

  Year prefix (a character vector of length one), Default: '20'

- yr_two_months_chr:

  Year two months (a character vector), Default: c("Jan", "Feb", "Mar",
  "Apr", "May", "Jun")

- what_1L_chr:

  What (a character vector of length one), Default: c("start", "end")

## Value

Date (a date vector)
