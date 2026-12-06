<div id="main" class="col-md-9" role="main">

# Compile population filters into the server filter-tree DSL

<div class="ref-description section level2">

Compile population filters into the server filter-tree DSL

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.compile_population_filter_tree(filters, default_operator = "and")
```

</div>

</div>

<div class="section level2">

## Arguments

-   filters:

    List of population-level `omop_filter` or `omop_filter_group`
    objects.

-   default_operator:

    Character; default Boolean operator (`"and"`).

</div>

<div class="section level2">

## Value

A nested population filter tree, or `NULL` if empty.

</div>

</div>
