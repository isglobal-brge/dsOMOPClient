<div id="main" class="col-md-9" role="main">

# Create a distinct-concept-count variable

<div class="ref-description section level2">

Produces a feature variable that counts the number of distinct concept
IDs per person in the specified table.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_n_distinct(table, name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   table:

    Character; source OMOP CDM table (e.g. `"condition_occurrence"`).

-   name:

    Character or `NULL`; output column name (auto-generated as
    `"n_distinct_<table>"` if `NULL`).

</div>

<div class="section level2">

## Value

An `omop_variable` object with `format = "n_distinct"` and a `$derived`
metadata field.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_variable`, `omop.feature.n_distinct`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(
  variables = omop_variable_n_distinct("condition_occurrence"),
  outputs = omop_output(type = "wide"))
} # }
```

</div>

</div>

</div>
