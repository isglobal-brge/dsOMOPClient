<div id="main" class="col-md-9" role="main">

# Create a Charlson Comorbidity Index variable

<div class="ref-description section level2">

Produces a derived variable computing the Charlson Comorbidity Index (17
categories, standard weights 1-6).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_charlson(name = "charlson")
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"charlson"`).

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "charlson"`.

</div>

</div>
