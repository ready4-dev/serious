# Get dataset from web zip

get_ds_from_web_zip() is a Get function that extracts data from an
object. Specifically, this function implements an algorithm to get
dataset from web zip. The function returns Dataset (an output object of
multiple potential types).

## Usage

``` r
get_ds_from_web_zip(
  file_1L_chr,
  url_1L_chr,
  mode_1L_chr = "wb",
  read_fn = read.csv,
  read_fn_args_ls = NULL
)
```

## Arguments

- file_1L_chr:

  File (a character vector of length one)

- url_1L_chr:

  Url (a character vector of length one)

- mode_1L_chr:

  Mode (a character vector of length one), Default: 'wb'

- read_fn:

  Read (a function), Default: read.csv

- read_fn_args_ls:

  Read function arguments (a list), Default: NULL

## Value

Dataset (an output object of multiple potential types)
