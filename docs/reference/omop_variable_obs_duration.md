<div id="main" class="col-md-9" role="main">

# Create an observation duration variable

<div class="ref-description section level2">

Produces a derived variable that computes the number of days between
`observation_period_start_date` and `observation_period_end_date`.
Multiple non-overlapping observation periods are handled explicitly: sum
all observed spells, or select the first, last, or longest spell.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_obs_duration(
  name = "obs_duration",
  period_policy = c("total", "first", "last", "longest")
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"obs_duration"`).

-   period_policy:

    Character; one of `"total"`, `"first"`, `"last"`, or `"longest"`.

</div>

<div class="section level2">

## Value

An `omop_variable` object with `format = "obs_duration"` and a
`$derived` metadata field.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_variable`, `omop_variable_age`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(variables = omop_variable_obs_duration(),
                      outputs = omop_output(type = "wide"))
} # }
```

</div>

</div>

</div>
