<div id="main" class="col-md-9" role="main">

# Validate a server-owned analysis pooling contract

<div class="ref-description section level2">

Validate a server-owned analysis pooling contract

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.validate_analysis_pooling_contract(contract, per_site = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   contract:

    Contract returned by omopAnalysisGetDS().

-   per_site:

    Optional named list of returned data frames. When supplied, each
    frame must have exactly the contracted schema, including empty
    frames.

</div>

<div class="section level2">

## Value

The validated contract, invisibly.

</div>

</div>
