# Update temporal variables

update_temporal_vars() is an Update function that edits an object, while
preserving core object attributes. Specifically, this function
implements an algorithm to update temporal variables. The function
returns Temporal variables (a character vector).

## Usage

``` r
update_temporal_vars(
  frequency_1L_chr = c("daily", "weekly", "monthly", "quarterly", "yearly", "fiscal"),
  temporal_vars_chr = make_temporal_vars()
)
```

## Arguments

- frequency_1L_chr:

  Frequency (a character vector of length one), Default: c("daily",
  "weekly", "monthly", "quarterly", "yearly", "fiscal")

- temporal_vars_chr:

  Temporal variables (a character vector), Default: make_temporal_vars()

## Value

Temporal variables (a character vector)
