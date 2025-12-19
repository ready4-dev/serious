# Make sampled values

make_sampled_values() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make sampled
values. The function returns Sampled (an output object of multiple
potential types).

## Usage

``` r
make_sampled_values(
  roll_back_xx,
  draws_int,
  fail_with_xx = NULL,
  filter_cdn_ls = NULL,
  variable_1L_chr = character(0)
)
```

## Arguments

- roll_back_xx:

  Roll back (an output object of multiple potential types)

- draws_int:

  Draws (an integer vector)

- fail_with_xx:

  Fail with (an output object of multiple potential types), Default:
  NULL

- filter_cdn_ls:

  Filter condition (a list), Default: NULL

- variable_1L_chr:

  Variable (a character vector of length one), Default: character(0)

## Value

Sampled (an output object of multiple potential types)
