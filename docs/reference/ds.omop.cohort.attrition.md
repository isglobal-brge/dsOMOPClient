<div id="main" class="col-md-9" role="main">

# Release an attrition table for a cohort or recipe

<div class="ref-description section level2">

Recomputes inclusion steps privately in one request. Cohort steps follow
`inclusion_criteria` in order. Recipe steps are the ordered children of
the selected population's top-level AND criterion; an OR or NOT tree is
a single step. The initial row retains index selection, parent and
coverage policies, but removes that population's eligibility criteria.
Each later row applies one more criterion. Counts are distinct persons,
never episode counts. No output table is published while counting.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.cohort.attrition(spec, ...)

recipe_attrition(recipe, population = "study", ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   spec:

    Cohort specification accepted by `ds.omop.cohort.create`.

-   ...:

    Arguments to `ds.omop.analysis.run` such as `symbol`, `datasources`
    and `type`. Scope belongs in the recipe/cohort definition, not an
    additional analysis scope. Convert a workspace-table recipe scope to
    a cohort with `ds.omop.cohort.from_table()` before requesting
    attrition.

-   recipe:

    An `omop_recipe`.

-   population:

    Name of the recipe's criteria or index population.

</div>

<div class="section level2">

## Value

Protected aggregate analysis result, including suppressed rows.

</div>

<div class="section level2">

## Details

Every count passes the existing minimum-person and small-cell
suppression rule. Publicly specified steps that fail the gate remain
present with an NA count and `status = "suppressed"`; zero and small
steps are indistinguishable. Per-site and pooled displays retain
suppressed steps. A pooled count requires a released count from every
site, including with permissive pooling settings; missing counts are
never inferred from other steps.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- list(type = "drug", concept_set = 1124300,
  inclusion_criteria = list(list(table = "condition_occurrence", concept_set = 201826)))
ds.omop.cohort.attrition(spec)
# A 20-person initial cohort narrowed to 12 then 2 persons returns released
# supported counts and a final suppressed row, never the number 2.
recipe <- recipe_library_instantiate("cohort.new_users", drug = 1124300L)
recipe_attrition(recipe, population = "new_users")
} # }
```

</div>

</div>

</div>
