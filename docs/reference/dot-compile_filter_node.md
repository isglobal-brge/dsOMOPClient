<div id="main" class="col-md-9" role="main">

# Compile a single filter or filter group into the server filter DSL

<div class="ref-description section level2">

Compile a single filter or filter group into the server filter DSL

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.compile_filter_node(f, level = NULL, table = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   f:

    An `omop_filter` or `omop_filter_group` object.

-   level:

    Character or `NULL`; if provided, filters at other levels are
    skipped.

-   table:

    Character or `NULL`; source OMOP table.

</div>

<div class="section level2">

## Value

A nested list node for the filter tree, or `NULL`.

</div>

</div>
