# Compute a FeatureExtraction covariate identifier

Compute a FeatureExtraction covariate identifier

## Usage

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

## Arguments

  - analysis\_id:
    
    FeatureExtraction analysis ID in this settings namespace.

  - concept\_id:
    
    Vocabulary concept ID (0 for non-concept covariates).

  - kind:
    
    ID encoding: concept, numeric, range, value\_concept, category or
    constant.

  - unit\_concept\_id:
    
    Unit ID for numeric-value covariates.

  - range\_group:
    
    1 below, 2 within, 3 above the recorded reference range.

  - value\_as\_concept\_id:
    
    Coded measurement/observation result concept ID.

  - value\_id:
    
    Category number for age group (floor(age/5)), calendar year, month,
    year\*100+month, or care site. These have conceptId 0 in
    covariateRef.

## Value

Exact numeric ID, within binary64 integer precision for OMOP INT
concepts.
