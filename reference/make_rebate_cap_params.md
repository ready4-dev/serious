# Make rebate cap parameters

make_rebate_cap_params() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make rebate cap
parameters. The function returns Parameters (a list).

## Usage

``` r
make_rebate_cap_params(
  data_tb,
  scenarios_xx,
  appointments_1L_chr = "Appointments",
  appointments_cdn_1L_chr = "Activity == \"Appointment\"",
  cancellations_cdn_1L_chr = "Activity == \"Cancellation\"",
  uids_xx = NULL
)
```

## Arguments

- data_tb:

  Data (a tibble)

- scenarios_xx:

  Scenarios (an output object of multiple potential types)

- appointments_1L_chr:

  Appointments (a character vector of length one), Default:
  'Appointments'

- appointments_cdn_1L_chr:

  Appointments condition (a character vector of length one), Default:
  'Activity == "Appointment"'

- cancellations_cdn_1L_chr:

  Cancellations condition (a character vector of length one), Default:
  'Activity == "Cancellation"'

- uids_xx:

  Unique identifiers (an output object of multiple potential types),
  Default: NULL

## Value

Parameters (a list)
