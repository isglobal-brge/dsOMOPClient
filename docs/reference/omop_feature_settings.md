<div id="main" class="col-md-9" role="main">

# Import FeatureExtraction settings and construct covariates

<div class="ref-description section level2">

Accepts FeatureExtraction 3.14.0 prespecified or detailed settings
objects, JSON text or a client-side JSON file. Template names are
matched to the pinned catalogue; supplied R functions and SQL are never
executed. Select explicit covariates using public vocabulary IDs (or a
study's upstream covariateRef). Person values remain private in ordinary
indexed recipes. Numeric variables select the declared full unit ID even
when upstream's modulo encoding collides. Ambiguous containing
observation periods produce private missing observation-time values.
Reference names describe the selected declarations; they do not infer
vocabulary labels or occurrence. Annual settings support DomainConcept
analyses and cannot be combined with temporal/sequence modes.
Post-coordinated covariates select the declared full concept/value pair,
retaining the upstream hash ID without selecting an observed-population
collision winner. This keeps each person's contribution independent of
other people. Colliding declarations require separate references.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_feature_settings(settings)

omop_fe_covariate(
  settings,
  analysis_id,
  concept_id = 0,
  unit_concept_id = NULL,
  range_group = NULL,
  value_as_concept_id = NULL,
  value_id = NULL,
  time_id = NULL,
  event_year = NULL
)

omop_fe_references(variables)
```

</div>

</div>

<div class="section level2">

## Arguments

-   settings:

    FeatureExtraction settings or an omop_fe_settings object.

-   analysis_id:

    FeatureExtraction analysis ID in this settings namespace.

-   concept_id:

    Vocabulary concept ID (0 for non-concept covariates).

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

-   time_id:

    Temporal interval number (starting at 1) or upstream sequence
    bucket; demographics have no timeId. Sequence buckets follow
    upstream SQL FLOOR(DATEDIFF(part,event,index)/interval), including
    negative values.

-   event_year:

    Event year when temporalAnnual is requested.

-   variables:

    List of variables constructed by omop_fe_covariate.

</div>

<div class="section level2">

## Value

omop_feature_settings returns parsed analyses and temporal reference
definitions. omop_fe_covariate returns a native recipe variable whose
name contains the upstream covariate ID. omop_fe_references returns
analysisRef, covariateRef and timeRef for the selected declarations.
References describe declarations, so observed hash-collision counts are
not returned. unitConceptId, valueAsConceptId and eventYear preserve the
declared identities.

</div>

</div>
