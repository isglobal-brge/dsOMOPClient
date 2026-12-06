<div id="main" class="col-md-9" role="main">

# Derive the exact server symbols owned by a plan execution

<div class="ref-description section level2">

Composite OHDSI-style outputs are split by the server into a fixed set
of symbols. Deriving that set from the requested output type/format
avoids treating stale, merely prefix-matching symbols as part of the
current run.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_expected_output_symbols(plan, out)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan`.

-   out:

    Named output-to-symbol mapping.

</div>

<div class="section level2">

## Value

Named list, one exact character vector per requested output.

</div>

</div>
