<div id="main" class="col-md-9" role="main">

# Extract filters (or groups containing filters) at a given level

<div class="ref-description section level2">

Extract filters (or groups containing filters) at a given level

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.extract_filters_by_level(filters, level)
```

</div>

</div>

<div class="section level2">

## Arguments

-   filters:

    List of `omop_filter` and/or `omop_filter_group` objects.

-   level:

    Character; the filter level to extract (`"population"`, `"row"`, or
    `"output"`).

</div>

<div class="section level2">

## Value

List of matching `omop_filter` or `omop_filter_group` objects.

</div>

</div>
