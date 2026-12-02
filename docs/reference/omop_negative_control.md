# Declare a negative-control outcome

A negative control is a study assumption (true relative risk 1), not a
claim established from the site's data. Concept sets are resolved
privately at each site; cohort inputs use the controller's existing
cohort table.

## Usage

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

## Arguments

  - outcome\_id:
    
    Study outcome identifier.

  - concepts:
    
    Numeric concept IDs or an omop\_concept\_set without mappings.

  - cohort\_id:
    
    Existing outcome cohort ID; alternative to concepts.

  - domain:
    
    OMOP event table for a concept outcome.

  - descendants, exclude\_descendants:
    
    Expand included/excluded concepts.

  - exclude:
    
    Excluded concept IDs.

## Value

An omop\_negative\_control definition, containing no patient data.
