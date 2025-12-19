# Update start end date

update_start_end_date() is an Update function that edits an object,
while preserving core object attributes. Specifically, this function
implements an algorithm to update start end date. The function returns
New dates (a list).

## Usage

``` r
update_start_end_date(
  end_dtm,
  start_dtm,
  index_day_1L_chr = "01",
  index_month_1L_chr = "07"
)
```

## Arguments

- end_dtm:

  End (a date vector)

- start_dtm:

  Start (a date vector)

- index_day_1L_chr:

  Index day (a character vector of length one), Default: '01'

- index_month_1L_chr:

  Index month (a character vector of length one), Default: '07'

## Value

New dates (a list)
