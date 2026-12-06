<div id="main" class="col-md-9" role="main">

# Create a sum variable

<div class="ref-description section level2">

Produces a feature variable that sums a numeric column per person for
records matching the concept set.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_sum(
  table,
  column,
  concept_id = NULL,
  concept_name = NULL,
  name = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   table:

    Character; source OMOP CDM table.

-   column:

    Character; numeric column to sum (e.g. `"days_supply"`,
    `"quantity"`).

-   concept_id:

    Integer or `NULL`; concept ID filter.

-   concept_name:

    Character or `NULL`; human-readable name.

-   name:

    Character or `NULL`; output column name (auto-generated if `NULL`).

</div>

<div class="section level2">

## Value

An `omop_variable` object with `format = "sum"` and a `$derived`
metadata field.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_variable`, `omop.feature.sum_value`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(
  variables = omop_variable_sum("drug_exposure", "days_supply",
                                concept_id = 1124300),
  outputs = omop_output(type = "wide"))
} # }
```

</div>

</div>

</div>
