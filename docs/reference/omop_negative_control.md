<div id="main" class="col-md-9" role="main">

# Declare a negative-control outcome

<div class="ref-description section level2">

A negative control is a study assumption (true relative risk 1), not a
claim established from the site's data. Concept sets are resolved
privately at each site; cohort inputs use the controller's existing
cohort table.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_negative_control(
  outcome_id,
  concepts = NULL,
  cohort_id = NULL,
  domain = "condition_occurrence",
  descendants = TRUE,
  exclude = numeric(),
  exclude_descendants = TRUE
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   outcome_id:

    Study outcome identifier.

-   concepts:

    Numeric concept IDs or an omop_concept_set without mappings.

-   cohort_id:

    Existing outcome cohort ID; alternative to concepts.

-   domain:

    OMOP event table for a concept outcome.

-   descendants, exclude_descendants:

    Expand included/excluded concepts.

-   exclude:

    Excluded concept IDs.

</div>

<div class="section level2">

## Value

An omop_negative_control definition, containing no patient data.

</div>

</div>
