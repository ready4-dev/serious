# Plot periods

plot_periods() is a Plot function that plots data. Specifically, this
function implements an algorithm to plot periods. The function returns
Periods (a plot).

## Usage

``` r
plot_periods(
  data_tb,
  colour_var_1L_chr,
  y_1L_chr,
  anonymous_1L_lgl = FALSE,
  colour_end_1L_chr = "#0e668b",
  end_1L_chr = "End",
  line_1L_int = 4,
  start_1L_chr = "Start",
  x_1L_chr = "Date"
)
```

## Arguments

- data_tb:

  Data (a tibble)

- colour_var_1L_chr:

  Colour variable (a character vector of length one)

- y_1L_chr:

  Y (a character vector of length one)

- anonymous_1L_lgl:

  Anonymous (a logical vector of length one), Default: FALSE

- colour_end_1L_chr:

  Colour end (a character vector of length one), Default: '#0e668b'

- end_1L_chr:

  End (a character vector of length one), Default: 'End'

- line_1L_int:

  Line (an integer vector of length one), Default: 4

- start_1L_chr:

  Start (a character vector of length one), Default: 'Start'

- x_1L_chr:

  X (a character vector of length one), Default: 'Date'

## Value

Periods (a plot)
