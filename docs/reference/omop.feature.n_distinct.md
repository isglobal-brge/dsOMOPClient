<div id="main" class="col-md-9" role="main">

# Create a distinct concept count feature specification

<div class="ref-description section level2">

Produces a feature spec that counts the number of distinct concept IDs
per person across all records in the table. Unlike other features, this
operates across all concepts rather than per-concept.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.n_distinct(concept_set = integer(0), name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs (default `integer(0)`, meaning all
    concepts in the table).

-   name:

    Character; optional custom name for the feature column.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "n_distinct"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.count`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.n_distinct()
plan <- ds.omop.plan.features(plan, "diversity",
  "condition_occurrence", specs = list(n_conditions = spec))
} # }
```

</div>

</div>

</div>
