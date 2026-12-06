<div id="main" class="col-md-9" role="main">

# Create a CHADS2 score variable

<div class="ref-description section level2">

Produces a derived variable computing the CHADS2 stroke risk score
(analysis_id 903 in FeatureExtraction). Components: CHF, Hypertension,
Age \>= 75, Diabetes, Stroke/TIA (x2).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_chads2(name = "chads2", reference_date = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"chads2"`).

-   reference_date:

    Date or `NULL`; date for the age component. When omitted, today's
    date is recorded at construction time.

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "chads2"`.

</div>

</div>
