<div id="main" class="col-md-9" role="main">

# Resolve the population a (possibly table-split) plan output belongs to

<div class="ref-description section level2">

A "long"/features output spanning multiple tables is split into
`<name>_<table>` children in the plan. To recover an output's
`population_id` we match the plan output name to a recipe output: a
direct hit wins; otherwise the longest recipe-output name it is prefixed
by (`<recipe_name>_...`) is its parent. Falls back to `"base"` when no
recipe output matches (defensive; should not happen for plan-built
outputs).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.recipe_output_population(plan_out_name, recipe_outputs, recipe_out_names)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan_out_name:

    Character; a name in `plan$outputs`.

-   recipe_outputs:

    Named list of `omop_output` objects.

-   recipe_out_names:

    Character vector; `names(recipe_outputs)`.

</div>

<div class="section level2">

## Value

Character; the target population ID.

</div>

</div>
