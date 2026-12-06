<div id="main" class="col-md-9" role="main">

# Create a DCSI score variable

<div class="ref-description section level2">

The Diabetes Complications Severity Index (analysis_id 902) uses ICD9CM
source codes mapped via concept_relationship to SNOMED targets (tiered
scoring: MAX tier per category, SUM across 7 categories, max total 13).
Requires ICD9CM vocabulary loaded in the CDM. Returns 0 for all persons
if concept_relationship mappings are not available.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_dcsi(name = "dcsi")
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"dcsi"`).

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "dcsi"`.

</div>

</div>
