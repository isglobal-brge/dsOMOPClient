<div id="main" class="col-md-9" role="main">

# Create a drug duration feature specification

<div class="ref-description section level2">

Produces a feature spec that computes the duration of drug exposure
records (`drug_exposure_end_date - drug_exposure_start_date`) and
aggregates per person using the specified function.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop.feature.drug_duration(concept_set, agg = "mean", name = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_set:

    Numeric vector of concept IDs, or an `omop_concept_set` object.

-   agg:

    Character; aggregation function — `"mean"`, `"sum"`, or `"max"`
    (default `"mean"`).

-   name:

    Character; optional custom name for the feature column.

</div>

<div class="section level2">

## Value

An `omop_feature_spec` object with `type = "drug_duration"`.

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
spec <- omop.feature.drug_duration(c(1124300), agg = "mean")
} # }
```

</div>

</div>

</div>
