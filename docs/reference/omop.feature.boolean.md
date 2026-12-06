<div id="main" class="col-md-9" role="main">

# Create a binary (presence/absence) feature specification

<div class="ref-description section level2">

Produces a feature spec that generates a boolean column indicating
whether the person has any records matching the concept set. When used
in a plan or recipe, the resulting column will contain `TRUE` (at least
one matching record) or `FALSE` (no matching records).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.boolean(concept_set, name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs, or an `omop_concept_set` object
    defining the concepts to match.

-   name:

    Character; optional custom name for the feature column. If `NULL`,
    auto-generated from the concept and table context.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "boolean"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.count`, `omop.feature.mean_value`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.boolean(c(201826))
plan <- ds.omop.plan.features(plan, "has_diabetes",
  "condition_occurrence", specs = list(diabetes = spec))
} # }
```

</div>

</div>

</div>
