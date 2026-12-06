<div id="main" class="col-md-9" role="main">

# Derive the exact reserved symbol family for an output mapping

<div class="ref-description section level2">

A base symbol can be reused across ordinary, sparse, temporal and
person-period executions. Clearing this finite reserved family prevents
a component from a previous representation being mistaken for the
current result while leaving unrelated prefix-sharing user objects
untouched.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_output_symbol_families(out)
```

</div>

</div>

<div class="section level2">

## Arguments

-   out:

    Named output-to-base-symbol mapping.

</div>

<div class="section level2">

## Value

Named list of exact reserved symbols per requested output.

</div>

</div>
