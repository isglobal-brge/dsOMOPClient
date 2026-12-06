<div id="main" class="col-md-9" role="main">

# Compute a FeatureExtraction covariate identifier

<div class="ref-description section level2">

Compute a FeatureExtraction covariate identifier

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_fe_id(
  analysis_id,
  concept_id = 0,
  kind = c("concept", "numeric", "range", "value_concept", "category", "constant"),
  unit_concept_id = NULL,
  range_group = NULL,
  value_as_concept_id = NULL,
  value_id = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   analysis_id:

    FeatureExtraction analysis ID in this settings namespace.

-   concept_id:

    Vocabulary concept ID (0 for non-concept covariates).

-   kind:

    ID encoding: concept, numeric, range, value_concept, category or
    constant.

-   unit_concept_id:

    Unit ID for numeric-value covariates.

-   range_group:

    1 below, 2 within, 3 above the recorded reference range.

-   value_as_concept_id:

    Coded measurement/observation result concept ID.

-   value_id:

    Category number for age group (floor(age/5)), calendar year, month,
    year\*100+month, or care site. These have conceptId 0 in
    covariateRef.

</div>

<div class="section level2">

## Value

Exact numeric ID, within binary64 integer precision for OMOP INT
concepts.

</div>

</div>
