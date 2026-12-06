<div id="main" class="col-md-9" role="main">

# Create an event count feature specification

<div class="ref-description section level2">

Produces a feature spec that generates an integer column containing the
number of records per person matching the concept set. Useful for
quantifying utilisation (e.g. number of visits, number of drug
dispensings).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.count(concept_set, name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs, or an `omop_concept_set` object
    defining the concepts to count.

-   name:

    Character; optional custom name for the feature column. If `NULL`,
    auto-generated from the concept and table context.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "count"`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.features`, `omop.feature.boolean`,
`omop.feature.mean_value`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
spec <- omop.feature.count(c(9201, 9202, 9203))
plan <- ds.omop.plan.features(plan, "visit_counts",
  "visit_occurrence", specs = list(n_visits = spec))
} # }
```

</div>

</div>

</div>
