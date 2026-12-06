<div id="main" class="col-md-9" role="main">

# Convert an omop_filter to a leaf node matching the server's .compileFilter()

<div class="ref-description section level2">

Convert an omop_filter to a leaf node matching the server's
.compileFilter()

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.filter_to_leaf(f, table = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   f:

    An `omop_filter` object.

-   table:

    Character or `NULL`; OMOP table used for standard date column
    inference.

</div>

<div class="section level2">

## Value

A list with `var`, `op`, and `value` fields, or an error when the filter
cannot be represented faithfully.

</div>

</div>
