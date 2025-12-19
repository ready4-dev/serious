# Make start end list

make_start_end_ls() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make start end
list. The function returns Start end (a list).

## Usage

``` r
make_start_end_ls(
  data_tb,
  by_1L_chr = "year",
  case_1L_chr = "UID",
  date_1L_chr = "Date",
  index_1L_lgl = TRUE,
  index_day_1L_chr = "01",
  index_month_1L_chr = "07",
  end_dtm = NULL,
  start_dtm = NULL
)
```

## Arguments

- data_tb:

  Data (a tibble)

- by_1L_chr:

  By (a character vector of length one), Default: 'year'

- case_1L_chr:

  Case (a character vector of length one), Default: 'UID'

- date_1L_chr:

  Date (a character vector of length one), Default: 'Date'

- index_1L_lgl:

  Index (a logical vector of length one), Default: TRUE

- index_day_1L_chr:

  Index day (a character vector of length one), Default: '01'

- index_month_1L_chr:

  Index month (a character vector of length one), Default: '07'

- end_dtm:

  End (a date vector), Default: NULL

- start_dtm:

  Start (a date vector), Default: NULL

## Value

Start end (a list)
