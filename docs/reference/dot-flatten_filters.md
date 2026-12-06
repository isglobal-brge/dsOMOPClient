<div id="main" class="col-md-9" role="main">

# Recursively flatten filter groups into individual filters at a given level

<div class="ref-description section level2">

Recursively flatten filter groups into individual filters at a given
level

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.flatten_filters(filters, level = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   filters:

    List of `omop_filter` and/or `omop_filter_group` objects.

-   level:

    Character or `NULL`; filter level to keep (`NULL` keeps all).

</div>

<div class="section level2">

## Value

Flat list of `omop_filter` objects.

</div>

</div>
