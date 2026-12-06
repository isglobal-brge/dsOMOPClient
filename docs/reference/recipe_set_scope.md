<div id="main" class="col-md-9" role="main">

# Set the recipe-level population scope

<div class="ref-description section level2">

Records a recipe-wide scope that the server folds into ONE cohort and
intersects into every population before extraction. The scope mixes an
optional cohort reference (a `dsomop_cohort_handle`, a
`cohort_definition_id`, or a server-side cohort table name) with zero or
more workspace `omop.table` symbol *names*; the sources are combined on
the person key by `combine` (`"union"`/`"intersect"`). The cohort
reference is normalised with the shared `.cohort_scope_arg` resolver
(the same one the exploration / analysis wrappers use) so the server
receives the value its `.resolveCohortArg` expects; table symbol names
travel as strings for the server to resolve to frames (matching the
`ds.omop.analysis.run` scope contract). Stored on `recipe$scope` and
serialized to `plan$scope` by `recipe_to_plan`. With no cohort and no
tables the scope is cleared (`recipe$scope <- NULL`), so a plain recipe
carries no scope and is byte-identical to one built without it.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_set_scope(recipe, cohort = NULL, tables = NULL, combine = "union")
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   cohort:

    Cohort reference or `NULL`.

-   tables:

    Character vector of `omop.table` symbol names, or `NULL`.

-   combine:

    Character; `"union"` (default) or `"intersect"`.

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_recipe`, `recipe_execute`, `recipe_to_plan`, `.cohort_scope_arg`

</div>

</div>

</div>
