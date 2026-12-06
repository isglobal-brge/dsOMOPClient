<div id="main" class="col-md-9" role="main">

# Check if a filter group contains any filter at a given level

<div class="ref-description section level2">

Check if a filter group contains any filter at a given level

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.group_has_level(group, level)
```

</div>

</div>

<div class="section level2">

## Arguments

-   group:

    An `omop_filter_group` object.

-   level:

    Character; the filter level to check for.

</div>

<div class="section level2">

## Value

Logical; `TRUE` if any descendant filter matches the level.

</div>

</div>
