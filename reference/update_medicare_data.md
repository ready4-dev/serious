# Update medicare data

update_medicare_data() is an Update function that edits an object, while
preserving core object attributes. Specifically, this function
implements an algorithm to update medicare data. The function returns
Medicare (a tibble).

## Usage

``` r
update_medicare_data(
  medicare_tb,
  measures_chr = character(0),
  years_chr = character(0)
)
```

## Arguments

- medicare_tb:

  Medicare (a tibble)

- measures_chr:

  Measures (a character vector), Default: character(0)

- years_chr:

  Years (a character vector), Default: character(0)

## Value

Medicare (a tibble)
