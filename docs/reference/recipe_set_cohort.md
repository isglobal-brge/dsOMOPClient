<div id="main" class="col-md-9" role="main">

# Set the base cohort definition for a recipe

<div class="ref-description section level2">

Updates the base population to reference an existing OMOP cohort
definition. During `recipe_to_plan`, this is compiled to
`ds.omop.plan.cohort` with `cohort_definition_id`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_set_cohort(recipe, cohort_definition_id)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   cohort_definition_id:

    Integer or `NULL`; cohort definition ID to use as the recipe base
    population. Use `NULL` to clear the reference.

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_recipe`, `recipe_to_plan`, `ds.omop.plan.cohort`

</div>

</div>

</div>
