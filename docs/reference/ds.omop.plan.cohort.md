<div id="main" class="col-md-9" role="main">

# Set a cohort filter on the plan

<div class="ref-description section level2">

Attaches a cohort definition to the plan, restricting all downstream
outputs to the selected cohort episodes. A person may therefore
contribute multiple episodes under the same definition, including
overlapping episodes. Exactly one of `cohort_definition_id` or `spec`
must be provided. Use `cohort_definition_id` to reference an existing
cohort definition, or `spec` to define a cohort inline using the DSL.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.cohort(plan, cohort_definition_id = NULL, spec = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

-   cohort_definition_id:

    Integer; ID of an existing cohort in the cohort table. Mutually
    exclusive with `spec`.

-   spec:

    Named list; inline cohort specification DSL describing inclusion
    criteria. Mutually exclusive with `cohort_definition_id`.

</div>

<div class="section level2">

## Value

The modified `omop_plan` with the cohort slot populated.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan`, `ds.omop.plan.cohort_membership`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.cohort(plan, cohort_definition_id = 42)

# Or with an inline spec
plan <- ds.omop.plan.cohort(plan, spec = list(
  sex = "Female", age_range = c(40, 65)
))
} # }
```

</div>

</div>

</div>
