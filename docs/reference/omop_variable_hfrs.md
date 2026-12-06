<div id="main" class="col-md-9" role="main">

# Create an HFRS score variable

<div class="ref-description section level2">

The Hospital Frailty Risk Score (analysis_id 926) uses ICD-10 source
codes mapped via concept_relationship to SNOMED targets (109 weighted
categories, decimal weights 0.1-7.1, binary presence x weight). Supports
both ICD10CM and ICD10 vocabularies. Returns 0 for all persons if
concept_relationship mappings are not available.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_hfrs(name = "hfrs")
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"hfrs"`).

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "hfrs"`.

</div>

</div>
