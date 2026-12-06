<div id="main" class="col-md-9" role="main">

# Generate a verbatim \`filters = list(...)\` argument value

<div class="ref-description section level2">

Generate a verbatim \`filters = list(...)\` argument value

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.codegen_filter_list(filters)
```

</div>

</div>

<div class="section level2">

## Arguments

-   filters:

    List of `omop_filter`/`omop_filter_group` objects.

</div>

<div class="section level2">

## Value

A `.codegen_raw()` string, or `NULL` when empty (so `.codegen_call()`
drops the argument).

</div>

</div>
