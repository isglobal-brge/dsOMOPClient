<div id="main" class="col-md-9" role="main">

# Medical history covariates (simple layer)

<div class="ref-description section level2">

One binary variable per item: 1 when the condition, drug or procedure
was recorded in the `days_before` days up to and including the index
date (`omop_ever(table, item, before = days_before)`). Each argument is
a vector of concept IDs (one variable per ID; vector names name the
variables) or a named list of concept IDs / `omop_concept_set`s (one
variable per element). Unnamed items are named
`<condition|drug|procedure>_<concept_id>`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_history(
  condition = NULL,
  drug = NULL,
  procedure = NULL,
  days_before = 365L
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   condition, drug, procedure:

    Items over `condition_occurrence`, `drug_exposure` and
    `procedure_occurrence`.

-   days_before:

    Lookback in days (`Inf`: any time up to the index).

</div>

<div class="section level2">

## Value

A named list of `omop_variable`s, for `omop_study(baseline = )` or
`omop_recipe(variables = )`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_ever`, `omop_study`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
omop_history(condition = c(diabetes = 201820, hypertension = 320128),
             drug = list(statins = omop_concept_set(1539403, descendants = TRUE)))
#> $diabetes
#> omop_variable: <unnamed>
#>    binary of condition_occurrence over [-365, 0] days from index
#>
#> $hypertension
#> omop_variable: <unnamed>
#>    binary of condition_occurrence over [-365, 0] days from index
#>
#> $statins
#> omop_variable: <unnamed>
#>    binary of drug_exposure over [-365, 0] days from index
#>
```

</div>

</div>

</div>
