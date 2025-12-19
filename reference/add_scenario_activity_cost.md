# Add scenario activity cost

add_scenario_activity_cost() is an Add function that updates an object
by adding new values to new or empty fields. Specifically, this function
implements an algorithm to add scenario activity cost. The function
returns Partial (a tibble).

## Usage

``` r
add_scenario_activity_cost(
  partial_tb,
  base_case_tb,
  unit_1L_chr = "Appointments"
)
```

## Arguments

- partial_tb:

  Partial (a tibble)

- base_case_tb:

  Base case (a tibble)

- unit_1L_chr:

  Unit (a character vector of length one), Default: 'Appointments'

## Value

Partial (a tibble)
