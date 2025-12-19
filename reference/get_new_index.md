# Get new index

get_new_index() is a Get function that extracts data from an object.
Specifically, this function implements an algorithm to get new index.
The function returns New index (a character vector of length one).

## Usage

``` r
get_new_index(
  frequency_1L_chr = c("daily", "weekly", "monthly", "quarterly", "yearly", "fiscal",
    "sub", "fiscalyear", "fiscalquarter", "weekday")
)
```

## Arguments

- frequency_1L_chr:

  Frequency (a character vector of length one), Default: c("daily",
  "weekly", "monthly", "quarterly", "yearly", "fiscal", "sub",
  "fiscalyear", "fiscalquarter", "weekday")

## Value

New index (a character vector of length one)
