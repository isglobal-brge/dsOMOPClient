<div id="main" class="col-md-9" role="main">

# Create an age variable

<div class="ref-description section level2">

Produces a derived variable that computes age from `year_of_birth`. With
`reference = "today"`, the constructor records today's ISO date in the
recipe so later executions remain reproducible. With
`reference = "index"`, age is computed relative to the cohort start
date.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_age(
  name = "age",
  reference = c("today", "index"),
  reference_date = NULL,
  year = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"age"`).

-   reference:

    Character; `"today"` or `"index"`.

-   reference_date:

    Date or `NULL`; explicit reference date (overrides `reference`).
    Only the year is used for age.

-   year:

    Integer or `NULL`; convenience shorthand for `reference_date` when
    you only care about a data-collection year (e.g. `year = 2024`).
    Overrides `reference`.

</div>

<div class="section level2">

## Value

An `omop_variable` object with `format = "age"` and a `$derived`
metadata field.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_variable`, `omop_variable_sex`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(variables = omop_variable_age(),
                      outputs = omop_output(type = "wide"))
} # }
```

</div>

</div>

</div>
